package xyz.kd5ujc.jlvm.difffuzz

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path, Paths, StandardOpenOption}

import cats.effect.std.Queue
import cats.effect.{ExitCode, IO, IOApp, Resource}
import cats.syntax.all._

import scala.concurrent.duration._

import xyz.kd5ujc.core.canonical.CanonicalJson
import xyz.kd5ujc.core.circe.CanonicalCirce
import xyz.kd5ujc.jlvm.{CryptoOps, Expr, Jlvm, JlvmErrorKind, Op, Parser, Site}
import xyz.kd5ujc.models.{jlvm_errors => views, jlvm_vectors => vectorModel}

import io.circe.Json
import io.circe.syntax._
import scodec.bits.ByteVector

/** The options of a run (tools/difffuzz/README.md). */
final case class Options(
  seed:         Option[Long] = None,
  cases:        Long = 10000,
  minutes:      Option[Double] = None,
  only:         Option[Long] = None,
  replay:       Option[Path] = None,
  vectors:      Boolean = false,
  batch:        Int = 200,
  rust:         Option[String] = Some("lang/rust/native/target/release/dilf4s-difffuzz"),
  ts:           Option[String] = Some("lang/ts/packages/jlvm/difffuzz/runner.ts"),
  lean:         Option[String] = None,
  node:         String = "node",
  tsWorkers:    Int = 2,
  rustWorkers:  Int = 1,
  leanWorkers:  Int = 2,
  out:          Path = Paths.get("target", "difffuzz"),
  shrinkBudget: Int = 3000,
  perSignature: Int = 2,
  dump:         Option[Path] = None,
  source:       Option[CaseSource] = None
)

object Options {

  enum Error {
    case InvalidNumber(option: String, input: String)
    case UnknownOption(input: String)
    case UnknownSource(input: String, known: Vector[String])
  }

  /** An option the run refuses once it knows what the option can name. */
  final case class Rejected(error: Error) extends RuntimeException {
    override def getMessage: String = error.toString
  }

  private def num[A](name: String, v: String, f: String => Option[A]): Either[Error, A] = f(v).toRight(Error.InvalidNumber(name, v))

  /**
   * The file a run writes its findings to, emptied when the run starts: `findings.jsonl`, or for a replay `replayed-`
   * and the replayed file's name, which is never the file the replay reads, so replaying findings keeps them.
   */
  def findings(o: Options): Path = o.out.resolve(replayedName(o).fold("findings.jsonl")(n => s"replayed-$n"))

  /**
   * The file a run writes the cases to that its deadline left unanswered by a runner, which `--replay` reads, emptied when
   * the run starts: `late.jsonl`, or for a replay `replayed-late-` and the replayed file's name.
   */
  def late(o: Options): Path = o.out.resolve(replayedName(o).fold("late.jsonl")(n => s"replayed-late-$n"))

  private def replayedName(o: Options): Option[String] = o.replay.map(r => Option(r.getFileName).fold("cases")(_.toString))

  @scala.annotation.tailrec
  def parse(args: List[String], o: Options = Options()): Either[Error, Options] = args match {
    case Nil => Right(o)
    case "--seed" :: v :: rest =>
      num("--seed", v, _.toLongOption) match { case Right(s) => parse(rest, o.copy(seed = Some(s))); case Left(e) => Left(e) }
    case "--cases" :: v :: rest =>
      num("--cases", v, _.toLongOption) match { case Right(n) => parse(rest, o.copy(cases = n)); case Left(e) => Left(e) }
    case "--minutes" :: v :: rest =>
      num("--minutes", v, _.toDoubleOption) match { case Right(m) => parse(rest, o.copy(minutes = Some(m))); case Left(e) => Left(e) }
    case "--case" :: v :: rest =>
      num("--case", v, _.toLongOption) match { case Right(i) => parse(rest, o.copy(only = Some(i))); case Left(e) => Left(e) }
    case "--batch" :: v :: rest =>
      num("--batch", v, _.toIntOption) match { case Right(n) => parse(rest, o.copy(batch = n.max(1))); case Left(e) => Left(e) }
    case "--ts-workers" :: v :: rest =>
      num("--ts-workers", v, _.toIntOption) match { case Right(n) => parse(rest, o.copy(tsWorkers = n.max(1))); case Left(e) => Left(e) }
    case "--rust-workers" :: v :: rest =>
      num("--rust-workers", v, _.toIntOption) match {
        case Right(n) => parse(rest, o.copy(rustWorkers = n.max(1))); case Left(e) => Left(e)
      }
    case "--lean-workers" :: v :: rest =>
      num("--lean-workers", v, _.toIntOption) match {
        case Right(n) => parse(rest, o.copy(leanWorkers = n.max(1))); case Left(e) => Left(e)
      }
    case "--shrink-budget" :: v :: rest =>
      num("--shrink-budget", v, _.toIntOption) match { case Right(n) => parse(rest, o.copy(shrinkBudget = n)); case Left(e) => Left(e) }
    case "--per-signature" :: v :: rest =>
      num("--per-signature", v, _.toIntOption) match { case Right(n) => parse(rest, o.copy(perSignature = n)); case Left(e) => Left(e) }
    case "--replay" :: f :: rest => parse(rest, o.copy(replay = Some(Paths.get(f))))
    case "--dump" :: f :: rest   => parse(rest, o.copy(dump = Some(Paths.get(f))))
    case "--source" :: s :: rest =>
      CaseSource.fromWire(s) match {
        case Some(c) => parse(rest, o.copy(source = Some(c)))
        case None    => Left(Error.UnknownSource(s, CaseSource.generated.map(_.wire)))
      }
    case "--vectors" :: rest        => parse(rest, o.copy(vectors = true))
    case "--rust" :: "none" :: rest => parse(rest, o.copy(rust = None))
    case "--rust" :: f :: rest      => parse(rest, o.copy(rust = Some(f)))
    case "--ts" :: "none" :: rest   => parse(rest, o.copy(ts = None))
    case "--ts" :: f :: rest        => parse(rest, o.copy(ts = Some(f)))
    case "--lean" :: "none" :: rest => parse(rest, o.copy(lean = None))
    case "--lean" :: f :: rest      => parse(rest, o.copy(lean = Some(f)))
    case "--node" :: f :: rest      => parse(rest, o.copy(node = f))
    case "--out" :: f :: rest       => parse(rest, o.copy(out = Paths.get(f)))
    case other :: _                 => Left(Error.UnknownOption(other))
  }
}

enum Fault {
  case Wire(cause: WireError)
  case Evaluation(cause: Evaluate.Error)
  case Transport(cause: Child.Error)
  case ReferenceThrew(cause: Throwable)
  case NameMismatch(expected: String, actual: String)
  case MissingReply
}

object Fault {

  /** What a runner the deadline cut off leaves for each case it had not answered: no fault of the case or the runner. */
  object Late {
    def unapply(fault: Fault): Boolean = fault match {
      case Transport(Child.Error.Deadline | Child.Error.CutOff(_, _)) => true
      case Transport(
            Child.Error.NoRecord(_, _, _) | Child.Error.Unterminated(_, _, _) | Child.Error.InputRefused(_, _) | Child.Error.Shutdown(_) |
            Child.Error.Surplus(_)
          ) =>
        false
      case Wire(_) | Evaluation(_) | ReferenceThrew(_) | NameMismatch(_, _) | MissingReply => false
    }
  }

  final case class Failure(error: Fault) extends RuntimeException(error.toString)
}

/** Where a runner's record differs from the reference's: one of the record's fields, or the runner's own fault. */
enum Field {
  case Program, Outcome, Gas, Fault, Invariant
}

final case class Diff(lang: String, field: Field) {
  override def toString: String = s"$lang:${field.toString.toLowerCase(java.util.Locale.ROOT)}"
}

/**
 * Every runner's reply for one case: the reference's first, and the Lean model's when it runs. `late` when the run's
 * deadline cut a runner off before it answered. What the others answered is still judged, and nothing is said of the one
 * cut off; such a case is not in the coverage tables, and never keeps a signature while shrinking.
 */
final case class Replies(
  scala:  Either[Fault, Record],
  others: Vector[(Peer, Either[Fault, Record])],
  model:  Option[ModelReply] = None
) {

  /** The runners the deadline cut off before they answered, by their labels. */
  def cut: Vector[String] =
    others.collect { case (peer, Left(Fault.Late())) => peer.label } ++
    model.collect { case ModelReply.Faulted(Fault.Late()) => ModelVerdict.label }

  def late: Boolean = cut.nonEmpty
}

/** Why a run fails with no case to show for it. */
enum RunFailure {

  /** The run was given no case, or cut off before its first: it says nothing. */
  case NoCase

  /** The run had this runner, and compared no case with it: whatever it ran says nothing of the runner. */
  case ComparedNothing(peer: Peer)

  /** The same of the Lean model. */
  case ModelComparedNothing

  /** A runner failed, by its worker's name, after it answered every case it was given. */
  case Runner(worker: String, error: Child.Error)
}

/** A case's outcome at its root operation, for the coverage table. */
final case class OpStats(reached: Long = 0, values: Long = 0, falses: Long = 0, refused: Long = 0, otherErrors: Long = 0) {
  def +(o: OpStats): OpStats =
    OpStats(reached + o.reached, values + o.values, falses + o.falses, refused + o.refused, otherErrors + o.otherErrors)
}

final case class Finding(signature: Set[Diff], original: FuzzCase, shrunk: FuzzCase, replies: Replies, source: CaseSource)

enum OutcomeKind {
  case Fault, Value
  case Error(kind: JlvmErrorKind)

  def label: String = this match {
    case OutcomeKind.Fault => "fault"
    case Value             => "value"
    case Error(kind)       => kind.wire
  }
}

enum FormKind {
  case Fault, Decoded
  case MissingIdentity(outcome: OutcomeKind)

  def label: String = this match {
    case FormKind.Fault           => "fault"
    case Decoded                  => "decoded"
    case MissingIdentity(outcome) => s"missing identity: ${outcome.label}"
  }
}

enum CryptoResult {
  case True, False, Value, WithCause, WithoutCause, Fault
  case OtherError(kind: JlvmErrorKind)
}

final case class Stats(
  cases:    Long = 0,
  bySource: Map[CaseSource, Long] = Map.empty,
  byRoot:   Map[Op, OpStats] = Map.empty,
  bySite:   Map[Site, Long] = Map.empty,
  byKind:   Map[OutcomeKind, Long] = Map.empty,
  forms:    Map[FormKind, Long] = Map.empty,
  boundary: Long = 0,
  late:     Long = 0,
  compared: Map[Peer, Long] = Map.empty,
  crypto:   Map[(Op, CryptoResult), Long] = Map.empty,
  findings: Vector[Finding] = Vector.empty,
  model:    Option[ModelStats] = None
)

/**
 * The differential driver: `tools/sbt "jlvm/Test/runMain xyz.kd5ujc.jlvm.difffuzz.DiffFuzz [options]"`, or
 * `tools/difffuzz/run.sh`. It generates cases from a seed (or replays a file, or the vectors), runs every case on the
 * reference in process and on the Rust and TypeScript runners in child processes, and on the Lean model's with `--lean`
 * ([[ModelReply]]), and compares each record exactly.
 * A mismatch is shrunk, keeping the same mismatch, and written to `findings.jsonl`; the run then exits non-zero.
 */
object DiffFuzz extends IOApp {

  private val ModelChunk = 4

  private val cborFalse = ByteVector(0xf4)
  private val cborTrue = ByteVector(0xf5)

  private def say(s: String): IO[Unit] = IO.blocking(System.out.println(s))

  /** The reference's record of `c` against `peer`'s, a position in JSON text counted as `peer` counts it. */
  private def compare(c: FuzzCase, peer: Peer, ref: Either[Fault, Record], other: Either[Fault, Record]): Set[Diff] = {
    val lang = peer.label
    (ref.map(Evaluate.measured(c, peer.units, _)), other) match {
      case (_, Left(Fault.Late())) => Set.empty
      case (Left(_), _)            => Set(Diff("scala", Field.Fault))
      case (_, Left(_))            => Set(Diff(lang, Field.Fault))
      case (Right(a), Right(b)) =>
        Set(
          Option.when(a.program != b.program)(Diff(lang, Field.Program)),
          Option.when(a.outcome != b.outcome)(Diff(lang, Field.Outcome)),
          Option.when(a.gasUsed != b.gasUsed)(Diff(lang, Field.Gas))
        ).flatten
    }
  }

  /**
   * Where each runner's record of `c` differs from the reference's, one the deadline cut off having none. `refused` finds the
   * call a refusal of `c` is about ([[Trace.refused]]).
   */
  def signature(c: FuzzCase, r: Replies, refused: FuzzCase => Option[Call]): Set[Diff] =
    r.others.flatMap { case (peer, o) => compare(c, peer, r.scala, o) }.toSet ++
    r.model.fold(Set.empty[Diff])(ModelVerdict.of(refused(c), c.gasLimit, r.scala, _).diffs)

  /**
   * The runners: the reference in process, the others in child processes, each language's batch split among its workers,
   * and the Lean model's workers, if it runs, given the cases no [[Exclusion]] keeps from it.
   */
  final class Runners(jlvm: Jlvm, trace: Trace, children: Vector[(Peer, Vector[Child])], model: Option[Vector[Child]] = None) {

    /** Ends every worker, and gives what went wrong with no case to blame ([[Child.finish]]). */
    val finish: IO[Vector[RunFailure]] =
      (children.flatMap(_._2) ++ model.toVector.flatten).parFlatTraverse(w => w.finish.map(_.map(RunFailure.Runner(w.lang, _))))

    /** The known difference that explains the model's outcome of `c`, if one does. */
    def known(c: FuzzCase, r: Replies): Option[KnownDifference] =
      r.model.flatMap(ModelVerdict.of(trace.refused(c), c.gasLimit, r.scala, _).known)

    def message(c: FuzzCase): Option[String] = Evaluate.message(jlvm, c)

    def invariant(c: FuzzCase, ref: Either[Fault, Record]): Set[Diff] =
      ref.flatMap(Evaluate.metered(attempt, c, _)) match {
        case Left(_)      => Set(Diff("scala", Field.Fault))
        case Right(true)  => Set.empty
        case Right(false) => Set(Diff("scala", Field.Invariant))
      }

    /** Every difference: between the runners, and of the reference from its own rules. */
    def diffs(c: FuzzCase, r: Replies): Set[Diff] = signature(c, r, trace.refused) ++ invariant(c, r.scala)

    /** The reference's record, or its fault: a case it cannot run, or an exception, which would be a bug of its own. */
    def attempt(c: FuzzCase): Either[Fault, Record] =
      Either.catchNonFatal(Evaluate.record(jlvm, c)).leftMap(Fault.ReferenceThrew(_)).flatMap(_.leftMap(Fault.Evaluation(_)))

    private def named(c: FuzzCase, actual: String): Either[Fault, Unit] =
      Either.cond(actual == c.name, (), Fault.NameMismatch(c.name, actual))

    private def parsed(c: FuzzCase, reply: Either[Fault, String]): Either[Fault, Record] =
      reply.flatMap(Record.fromLine(_).leftMap(Fault.Wire(_))).flatTap(r => named(c, r.name))

    private def parsedModel(c: FuzzCase, reply: Either[Fault, String]): ModelReply =
      reply
        .flatMap(CapRecord.fromModel(_).leftMap(Fault.Wire(_)))
        .flatTap(r => named(c, r.fold(_.name, _.name)))
        .fold(ModelReply.Faulted(_), _.fold(ModelReply.OverCap(_), ModelReply.Answered(_)))

    private def modelled(workers: Vector[Child], cases: Vector[FuzzCase], deadline: FiniteDuration): IO[Vector[ModelReply]] = {
      val rules = cases.map(Exclusion.of)
      val runnable = cases.zip(rules).collect { case (c, None) => c }
      // a case can take the model a thousand times another's time, so a worker takes a few at a time as it comes free
      Queue
        .unbounded[IO, Child]
        .flatTap(free => workers.traverse_(free.offer))
        .flatMap(free =>
          runnable.grouped(ModelChunk).toVector.parFlatTraverse { chunk =>
            Resource
              .make(free.take)(free.offer)
              .use(_.run(chunk.map(FuzzCase.transport), deadline = deadline))
              .map(chunk.zip(_))
          }
        )
        .map { answered =>
          val replies = answered.map { case (c, reply) => parsedModel(c, reply.leftMap(Fault.Transport(_))) }
          // the cases given to the model, in order, each take the next reply
          rules
            .foldLeft((Vector.empty[ModelReply], replies)) {
              case ((done, rest), Some(rule)) => (done :+ ModelReply.Excluded(rule), rest)
              case ((done, rest), None)       => (done :+ rest.headOption.getOrElse(ModelReply.Faulted(Fault.MissingReply)), rest.drop(1))
            }
            ._1
        }
    }

    private def split[A](xs: Vector[A], n: Int): Vector[Vector[A]] = {
      val size = (xs.size + n - 1) / n.max(1)
      if (size == 0) Vector.empty else xs.grouped(size).toVector
    }

    def batch(cases: Vector[FuzzCase], deadline: FiniteDuration = Child.Never): IO[Vector[Replies]] = {
      val lines = cases.map(FuzzCase.transport)
      val ref = cases.traverse(c => IO(attempt(c)))
      val others = children.parTraverse {
        case (lang, workers) =>
          split(lines, workers.size)
            .zip(workers)
            .parTraverse { case (chunk, w) => w.run(chunk, deadline = deadline) }
            .map(rs => lang -> rs.flatten)
      }
      (ref, others, model.traverse(modelled(_, cases, deadline))).parMapN { (rs, os, ms) =>
        cases.indices.toVector.map(i =>
          Replies(
            rs(i),
            os.map {
              case (lang, xs) => lang -> parsed(cases(i), xs.lift(i).toRight(Fault.MissingReply).flatMap(_.leftMap(Fault.Transport(_))))
            },
            ms.map(_.lift(i).getOrElse(ModelReply.Faulted(Fault.MissingReply)))
          )
        )
      }
    }
  }

  private def runners(o: Options, jlvm: Jlvm, trace: Trace): Resource[IO, Runners] = {
    val cwd = Paths.get("").toAbsolutePath
    def log(name: String) = o.out.resolve(s"$name.stderr").toFile
    val rust =
      o.rust.toVector.map(bin =>
        (Peer.Rust, (0 until o.rustWorkers).toVector.map(i => Child(s"rust$i", List(bin), cwd, log(Peer.Rust.label))))
      )
    val ts = o.ts.toVector.map(script =>
      (
        Peer.Ts,
        (0 until o.tsWorkers).toVector.map(i =>
          Child(
            s"ts$i",
            List(o.node, "--experimental-strip-types", "--disable-warning=ExperimentalWarning", script),
            cwd,
            log(Peer.Ts.label)
          )
        )
      )
    )
    val lean = o.lean.map(bin => (0 until o.leanWorkers).toVector.map(i => Child(s"lean$i", List(bin), cwd, log(ModelVerdict.label))))
    ((rust ++ ts).traverse { case (peer, ws) => ws.sequence.map(peer -> _) }, lean.traverse(_.sequence))
      .mapN(new Runners(jlvm, trace, _, _))
  }

  // ─── coverage ───

  private def root(c: FuzzCase): Option[Op] =
    (c.source match {
      case FuzzCase.Source.Surface(t) => Parser.parse(t)
      case FuzzCase.Source.Form(b)    => Parser.decode(b)
    }).toOption.flatMap(_.expr match {
      case Expr.Apply(op, _)  => Some(op)
      case Expr.Spread(op, _) => Some(op)
      case _                  => None
    })

  private def modelled(s: Stats, g: Generated, replies: Replies, known: Option[KnownDifference]): Option[ModelStats] =
    replies.model.fold(s.model)(m => Some(s.model.getOrElse(ModelStats()).count(g.source, root(g.c), known, replies.scala, m)))

  /** The cases compared with each runner so far, `replies`' with those that gave a record beside the reference's. */
  private def comparedWith(s: Stats, replies: Replies): Map[Peer, Long] =
    replies.others.collect { case (peer, Right(_)) if replies.scala.isRight => peer }
      .foldLeft(s.compared)((m, peer) => m.updatedWith(peer)(n => Some(n.getOrElse(0L) + 1)))

  /** A case the deadline cut a runner off from: only what the others and the model answered of it is counted, as it was compared. */
  private def cut(s: Stats, g: Generated, replies: Replies, known: Option[KnownDifference]): Stats =
    s.copy(late = s.late + 1, compared = comparedWith(s, replies), model = modelled(s, g, replies, known))

  private def count(s: Stats, g: Generated, replies: Replies, known: Option[KnownDifference]): Stats = {
    val rec = replies.scala.toOption
    val called = root(g.c)
    val kind = rec.map(_.outcome).fold[OutcomeKind](OutcomeKind.Fault) {
      case Record.Outcome.Value(_) => OutcomeKind.Value
      case Record.Outcome.Error(e) => OutcomeKind.Error(e.kind)
    }
    val site = rec.map(_.outcome).collect { case Record.Outcome.Error(e) => Record.site(e) }.flatten
    val atRoot = called.map { op =>
      op -> rec.map(_.outcome).fold(OpStats(reached = 1, otherErrors = 1)) {
        case Record.Outcome.Value(`cborFalse`)                      => OpStats(reached = 1, falses = 1)
        case Record.Outcome.Value(_)                                => OpStats(reached = 1, values = 1)
        case Record.Outcome.Error(e) if Record.site(e).contains(op) => OpStats(reached = 1, refused = 1)
        case Record.Outcome.Error(_)                                => OpStats(reached = 1, otherErrors = 1)
      }
    }
    val form = g.c.source match {
      case FuzzCase.Source.Form(_) =>
        Some(rec.fold[FormKind](FormKind.Fault)(x => if (x.program.isDefined) FormKind.Decoded else FormKind.MissingIdentity(kind)))
      case _ => None
    }
    // a cryptographic operation at the root: true, false, another value, a Crypto refusal with or without a cause
    val crypto = atRoot.map(_._1).filter(Corpus.crypto.contains).map { op =>
      op -> rec.map(_.outcome).fold[CryptoResult](CryptoResult.Fault) {
        case Record.Outcome.Value(`cborTrue`)                            => CryptoResult.True
        case Record.Outcome.Value(`cborFalse`)                           => CryptoResult.False
        case Record.Outcome.Value(_)                                     => CryptoResult.Value
        case Record.Outcome.Error(views.JlvmError.Crypto(_, _, Some(_))) => CryptoResult.WithCause
        case Record.Outcome.Error(views.JlvmError.Crypto(_, _, None))    => CryptoResult.WithoutCause
        case Record.Outcome.Error(other)                                 => CryptoResult.OtherError(other.kind)
      }
    }
    s.copy(
      cases = s.cases + 1,
      bySource = s.bySource.updatedWith(g.source)(n => Some(n.getOrElse(0L) + 1)),
      byRoot = atRoot.fold(s.byRoot) { case (op, st) => s.byRoot.updatedWith(op)(x => Some(x.fold(st)(_ + st))) },
      bySite = site.fold(s.bySite)(x => s.bySite.updatedWith(x)(n => Some(n.getOrElse(0L) + 1))),
      byKind = s.byKind.updatedWith(kind)(n => Some(n.getOrElse(0L) + 1)),
      forms = form.fold(s.forms)(f => s.forms.updatedWith(f)(n => Some(n.getOrElse(0L) + 1))),
      boundary = s.boundary + (if (g.boundary) 1L else 0L),
      compared = comparedWith(s, replies),
      crypto = crypto.fold(s.crypto)(k => s.crypto.updatedWith(k)(n => Some(n.getOrElse(0L) + 1))),
      model = modelled(s, g, replies, known)
    )
  }

  def table(s: Stats): String = {
    val header = f"${"operation"}%-26s ${"root"}%9s ${"value"}%9s ${"false"}%9s ${"refused"}%9s ${"other"}%9s ${"refused anywhere"}%17s"
    val rows = Op.values.toVector.map { op =>
      val st = s.byRoot.getOrElse(op, OpStats())
      f"${op.wire}%-26s ${st.reached}%9d ${st.values}%9d ${st.falses}%9d ${st.refused}%9d ${st.otherErrors}%9d ${s.bySite.getOrElse(op, 0L)}%17d"
    }
    val unreached = Op.values.toVector.filter(op => s.byRoot.get(op).forall(_.reached == 0)).map(_.wire)
    (List(
      s"cases: ${s.cases}; by source: ${s.bySource.toList.map { case (k, n) => k.wire -> n }.sorted.map { case (k, n) => s"$k $n" }.mkString(", ")}",
      s"at the exact cost or one below it: ${s.boundary}",
      s"not counted, a runner cut off by the deadline (its other records judged, the case in late.jsonl): ${s.late}",
      s"compared with the reference: ${
          if (s.compared.isEmpty) "none"
          else s.compared.toList.map { case (p, n) => p.label -> n }.sorted.map { case (p, n) => s"$p $n" }.mkString(", ")
        }",
      s"outcomes: ${s.byKind.toList.map { case (k, n) => k.label -> n }.sorted.map { case (k, n) => s"$k $n" }.mkString(", ")}",
      s"canonical forms: ${s.forms.toList.map { case (k, n) => k.label -> n }.sorted.map { case (k, n) => s"$k $n" }.mkString(", ")}",
      s"var refusals: ${s.bySite.getOrElse(Site.Var, 0L)}",
      s"operations never at the root: ${if (unreached.isEmpty) "none" else unreached.mkString(", ")}",
      header
    ) ++ rows ++ List(
      "",
      "cryptographic operations at the root: true, false, another value, Crypto with a cause, Crypto without one, other",
      f"${"operation"}%-26s ${"true"}%9s ${"false"}%9s ${"value"}%9s ${"cause"}%9s ${"crypto"}%9s ${"other"}%9s"
    ) ++ Op.values.toVector.filter(Corpus.crypto.contains).map { op =>
      val n = (k: CryptoResult) => s.crypto.getOrElse(op -> k, 0L)
      val other = s.crypto.collect { case ((`op`, CryptoResult.OtherError(_) | CryptoResult.Fault), v) => v }.sum
      f"${op.wire}%-26s ${n(CryptoResult.True)}%9d ${n(CryptoResult.False)}%9d ${n(CryptoResult.Value)}%9d ${n(CryptoResult.WithCause)}%9d ${n(CryptoResult.WithoutCause)}%9d ${other}%9d"
    } ++ s.model.toList.flatMap("" :: _.lines)).mkString("\n")
  }

  // ─── shrinking ───

  /**
   * Shrinks `c`, keeping its signature, within `budget` candidates in all and before `deadline` (the run's `--minutes`):
   * each round tries candidates in groups of 40 and moves to the first that keeps the signature. What it gives is the last
   * case that had the signature and the very replies that had it, `c` with `replies` if no other did: a fault that does
   * not happen again is shown as it happened. A candidate keeps the name its runners answered under.
   */
  private def shrink(
    runners:  Runners,
    budget:   Int,
    deadline: FiniteDuration,
    c:        FuzzCase,
    replies:  Replies,
    sig:      Set[Diff]
  ): IO[(FuzzCase, Replies)] = {
    def keeps(cs: Vector[FuzzCase]): IO[Option[(FuzzCase, Replies)]] =
      runners.batch(cs, deadline).map(rs => cs.zip(rs).find { case (x, r) => !r.late && runners.diffs(x, r) == sig })
    val reprinted = c.source match {
      case FuzzCase.Source.Surface(t) =>
        Sj.readJson(t).map(j => c.copy(source = FuzzCase.Source.Surface(Sj.print(Sj.fromCirce(j)))))
      case FuzzCase.Source.Form(_) => None
    }
    // a round's progress: the candidates it has run, the first that kept the signature, whether the deadline passed
    final case class Round(used: Int, found: Option[(FuzzCase, Replies)], late: Boolean)
    def step(kept: (FuzzCase, Replies), asTree: Boolean, left: Int): IO[(FuzzCase, Replies)] = {
      val cur = kept._1
      val m = Shrink.measure(cur)
      val cands = Shrink.candidates(cur, asTree).filter(x => Shrink.measure(x) < m).take(left.max(0).min(400)).toVector.zipWithIndex.map {
        case (x, i) => x.copy(name = s"${c.name} shrink $left.$i")
      }
      cands
        .grouped(40)
        .toVector
        .foldLeftM(Round(0, None, false)) {
          case (Round(used, None, false), group) =>
            IO.monotonic.flatMap { now =>
              if (now >= deadline) IO.pure(Round(used, None, true))
              else keeps(group).map(found => Round(used + group.size, found, false))
            }
          case (done, _) => IO.pure(done)
        }
        .flatMap {
          case Round(used, Some(next), _) => step(next, asTree, left - used)
          case _                          => IO.pure(kept)
        }
    }
    for {
      tree  <- reprinted.flatTraverse(r => keeps(Vector(r)))
      small <- step(tree.getOrElse(c -> replies), tree.isDefined, budget)
    } yield small
  }

  // ─── output ───

  private def recordJson(r: Either[Fault, Record]): Json = r.fold(e => Json.obj("fault" -> e.toString.asJson), Record.json)

  /** Every runner's record of a case, by its label. */
  private def recordsJson(r: Replies): List[(String, Json)] =
    ("scala" -> recordJson(r.scala)) :: r.others.toList.map { case (peer, x) => peer.label -> recordJson(x) } ++
    r.model.map(m => ModelVerdict.label -> ModelReply.json(m))

  /** A finding's line: `stage` is `found` for the case as generated (written before shrinking starts), then `shrunk`. */
  private def findingJson(f: Finding, stage: String): Json =
    Json.obj(
      "stage"     -> stage.asJson,
      "signature" -> f.signature.toList.map(_.toString).sorted.asJson,
      "source"    -> f.source.wire.asJson,
      "shrunk"    -> FuzzCase.row(f.shrunk),
      "records"   -> Json.fromFields(recordsJson(f.replies)),
      "original"  -> FuzzCase.row(f.original)
    )

  private def append(path: Path, line: String): IO[Unit] =
    IO.blocking {
      Files.write(path, (line + "\n").getBytes(UTF_8), StandardOpenOption.CREATE, StandardOpenOption.APPEND)
      ()
    }

  // ─── a batch, its findings, and the run ───

  private[difffuzz] def judge(
    o:        Options,
    runners:  Runners,
    deadline: FiniteDuration,
    gs:       Vector[Generated],
    rs:       Vector[Replies],
    stats:    Stats
  ): IO[Stats] = {
    val counted = gs.zip(rs).foldLeft(stats) {
      case (s, (g, r)) =>
        val known = runners.known(g.c, r)
        if (r.late) cut(s, g, r, known) else count(s, g, r, known)
    }
    val dumped = o.dump.fold(IO.unit) { path =>
      append(
        path,
        gs.zip(rs)
          .map {
            case (g, r) =>
              Json
                .obj(
                  "case"    -> FuzzCase.row(g.c),
                  "source"  -> g.source.wire.asJson,
                  "scala"   -> recordJson(r.scala),
                  "message" -> runners.message(g.c).asJson
                )
                .noSpaces
          }
          .mkString("\n")
      )
    }
    // a case a runner had not answered when it was stopped says nothing of that runner, so it is kept to be run again, and
    // the first of each runner's, one it may have hung on, is named
    val unanswered = gs.zip(rs).collect { case (g, r) if r.late => FuzzCase.row(g.c).noSpaces }
    val firsts = gs.zip(rs).flatMap { case (g, r) => r.cut.map(_ -> g.c.name) }.distinctBy(_._1)
    val kept = (append(Options.late(o), unanswered.mkString("\n")) *>
      say(s"cut off by the deadline: ${firsts.map { case (runner, name) => s"$runner from $name" }.mkString(", ")}"))
      .whenA(unanswered.nonEmpty)
    dumped *> kept *> gs.zip(rs).foldLeftM(counted) {
      case (s, (g, r)) =>
        val sig = runners.diffs(g.c, r)
        if (sig.isEmpty) IO.pure(s)
        else {
          val seen = s.findings.count(_.signature == sig)
          val found = Finding(sig, g.c, g.c, r, g.source)
          val label = s"MISMATCH ${sig.toList.map(_.toString).sorted.mkString(" ")}: ${g.c.name}"
          // the case as generated is saved first, so a run cut short while shrinking still keeps it
          val saved = append(Options.findings(o), findingJson(found, "found").noSpaces)
          val shrunk =
            if (g.referenceFault.nonEmpty || seen >= o.perSignature || o.shrinkBudget <= 0) say(label).as(found)
            else
              shrink(runners, o.shrinkBudget, deadline, g.c, r, sig).flatMap {
                case (small, replies) =>
                  val f = Finding(sig, g.c, small, replies, g.source)
                  say(s"$label\n  shrunk: ${FuzzCase.row(small).noSpaces.take(2000)}") *>
                  append(Options.findings(o), findingJson(f, "shrunk").noSpaces).as(f)
              }
          saved *> shrunk.map(f => s.copy(findings = s.findings :+ f))
        }
    }
  }

  /** When `--minutes` runs out, counted from `started`; with no `--minutes`, never. */
  private def deadline(o: Options, started: FiniteDuration): FiniteDuration =
    o.minutes.fold(Child.Never)(m => started + (m * 60000).toLong.millis)

  private def campaign(o: Options, runners: Runners, gen: Generator, seed: Long): IO[Stats] = {
    val total = o.only.fold(o.cases)(_ => 1L)
    def loop(next: Long, stats: Stats, started: FiniteDuration): IO[Stats] =
      IO.monotonic.flatMap { now =>
        val late = now >= deadline(o, started)
        if (next >= total || late) IO.pure(stats)
        else {
          val idx = o.only.fold((next until (next + o.batch).min(total)).toVector)(i => Vector(i))
          idx.traverse(i => IO(gen(seed, i))).flatMap { gs =>
            runners
              .batch(gs.map(_.c), deadline(o, started))
              .map(rs => gs.zip(rs).map { case (g, r) => g.replies(r) })
              .flatTap { rs =>
                // one case alone (`--case`): the case and every runner's record
                o.only.fold(IO.unit) { _ =>
                  gs.zip(rs).traverse_ {
                    case (g, r) =>
                      say(FuzzCase.row(g.c).spaces2) *>
                      recordsJson(r).traverse_ { case (lang, x) => say(s"$lang: ${x.noSpaces}") }
                  }
                }
              }
              .flatMap(rs => judge(o, runners, deadline(o, started), gs, rs, stats))
              .flatTap { s =>
                val step = o.batch * 25L
                say(s"${s.cases} cases, ${s.findings.size} mismatches, ${(now - started).toSeconds}s")
                  .whenA((next + idx.size) / step != next / step)
              }
              .flatMap(loop(next + idx.size, _, started))
          }
        }
      }
    IO.monotonic.flatMap(loop(0, Stats(), _))
  }

  /** The `jlvm_v7.json` cases, each record checked against its row as well as the reference's against the others'. */
  private def vectors(runners: Runners): IO[Stats] =
    IO.blocking(new String(Files.readAllBytes(xyz.kd5ujc.jlvm.JlvmVectors.path), UTF_8))
      .flatMap(text =>
        CanonicalJson
          .parse(text)
          .leftMap(WireError.Canonical(_))
          .flatMap(vectorModel.JlvmVectors.codec.decoder.decode(_).leftMap(WireError.Decode(_)))
          .leftMap(WireError.Failure(_))
          .liftTo[IO]
      )
      .flatMap(_.cases.traverse { row =>
        vectorModel.JlvmOutcome.codec
          .encode(row.outcome)
          .flatMap(CanonicalCirce.toCirce)
          .leftMap(e => WireError.Failure(WireError.Canonical(e)))
          .liftTo[IO]
          .map(out => row.name -> (out.mapObject(_.remove("json")), row.gasUsed))
      }.map(_.toMap))
      .flatMap { expected =>
        Corpus.cases.flatMap { cases =>
          cases.grouped(200).toVector.foldLeftM(Stats()) { (stats, group) =>
            runners.batch(group).flatMap { rs =>
              group.zip(rs).foldLeftM(stats) {
                case (s, (c, r)) =>
                  val against = (r.others.map { case (peer, x) => peer.label -> x } :+ ("scala" -> r.scala)).flatMap {
                    case (lang, rec) =>
                      val ok = rec.toOption.zip(expected.get(c.name)).exists {
                        case (x, (out, g)) =>
                          Record.outcomeJson(x.outcome) == out && BigInt(x.gasUsed) == g
                      }
                      Option.unless(ok)(Diff(lang, Field.Outcome))
                  }.toSet
                  val sig = runners.diffs(c, r) ++ against
                  val counted = count(s, Generated(c, CaseSource.SharedVector, false), r, runners.known(c, r))
                  if (sig.isEmpty) IO.pure(counted)
                  else
                    say(s"MISMATCH ${sig.mkString(" ")}: ${c.name}") *>
                    IO.pure(counted.copy(findings = counted.findings :+ Finding(sig, c, c, r, CaseSource.SharedVector)))
              }
            }
          }
        }
      }

  private def replay(o: Options, runners: Runners, path: Path): IO[Stats] =
    IO.blocking(new String(Files.readAllBytes(path), UTF_8)).flatMap { text =>
      val rows = io.circe.parser
        .parse(text)
        .toOption
        .flatMap(_.hcursor.downField("cases").values)
        .fold {
          text.linesIterator.filter(_.trim.nonEmpty).toVector.traverse(WireError.json)
        }(xs => Right(xs.toVector))
      rows
        .flatMap(_.traverse(j => j.hcursor.downField("shrunk").success.fold(FuzzCase.fromRow(j.hcursor))(FuzzCase.fromRow)))
        .leftMap(WireError.Failure(_))
        .liftTo[IO]
        .flatMap { cases =>
          val gs = cases.map(Generated(_, CaseSource.Replay, false))
          IO.monotonic.flatMap { started =>
            gs.grouped(o.batch)
              .toVector
              .foldLeftM(Stats())((s, g) =>
                runners.batch(g.map(_.c), deadline(o, started)).flatMap(judge(o, runners, deadline(o, started), g, _, s))
              )
          }
        }
    }

  /**
   * Why a run says nothing of a runner it had: it compared no case with it, however few cases it had or however soon it was
   * cut off. A run of the reference alone needs a case.
   */
  private[difffuzz] def comparedNothing(o: Options, stats: Stats): Vector[RunFailure] =
    Option.when(stats.cases + stats.late == 0)(RunFailure.NoCase).toVector ++
    Vector(o.rust.as(Peer.Rust), o.ts.as(Peer.Ts)).flatten.filterNot(stats.compared.contains).map(RunFailure.ComparedNothing(_)) ++
    Option.when(o.lean.isDefined && stats.model.forall(_.judged == 0))(RunFailure.ModelComparedNothing)

  def run(args: List[String]): IO[ExitCode] =
    Options
      .parse(args)
      .fold(
        e => IO.blocking(System.err.println(s"difffuzz: $e")).as(ExitCode(2)),
        o =>
          for {
            seed <- o.seed.fold(IO.realTime.map(_.toMillis))(IO.pure)
            _    <- IO.blocking(Files.createDirectories(o.out))
            _    <- List(Options.findings(o), Options.late(o)).traverse_(f => IO.blocking(Files.deleteIfExists(f)))
            _ <- say(
              s"difffuzz: seed $seed (reproduce: --seed $seed), runners: scala${o.rust.fold("")(_ => " rust")}${o.ts.fold("")(_ => " ts")}${o.lean.fold("")(_ => " lean")}"
            )
            jlvm  <- Jlvm.reference[IO]
            trace <- CryptoOps.reference[IO].map(new Trace(_))
            ran <- runners(o, jlvm, trace).use { rs =>
              ((o.vectors, o.replay) match {
                case (true, _)    => vectors(rs)
                case (_, Some(p)) => replay(o, rs, p)
                case (false, None) =>
                  Corpus.load.flatMap { corpus =>
                    val gen = new Generator(corpus, rs.attempt, o.source)
                    o.source.filterNot(gen.names.contains).fold(campaign(o, rs, gen, seed)) { s =>
                      IO.raiseError(Options.Rejected(Options.Error.UnknownSource(s.wire, gen.names.map(_.wire))))
                    }
                  }
              }).product(rs.finish)
            }
            (stats, shutdown) = ran
            failures = comparedNothing(o, stats) ++ shutdown
            summary = failures.map(f => s"FAILED $f\n").mkString + table(stats) + s"\nmismatches: ${stats.findings.size}" +
              stats.findings
                .groupBy(_.signature)
                .toList
                .map { case (k, fs) => s"\n  ${k.toList.map(_.toString).sorted.mkString(" ")}: ${fs.size}" }
                .mkString
            _ <- say(summary)
            _ <- IO.blocking(Files.write(o.out.resolve("summary.txt"), (s"seed $seed\n" + summary + "\n").getBytes(UTF_8)))
          } yield if (stats.findings.isEmpty && failures.isEmpty) ExitCode.Success else ExitCode.Error
      )
}
