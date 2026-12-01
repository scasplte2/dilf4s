package xyz.kd5ujc.crypto.vrf

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Paths}

import cats.syntax.all._

import xyz.kd5ujc.core.hash.{Hasher, Sha256}
import xyz.kd5ujc.crypto.curve25519.Point
import xyz.kd5ujc.crypto.vrf.VrfError.Subject
import xyz.kd5ujc.models.crypto_errors.VrfErrorKind

import cafe.cryptography.curve25519.Scalar
import scodec.bits.ByteVector
import weaver.SimpleIOSuite

/** Replays the libsodium (Cardano) oracle corpus against [[Vrf.draft03]]; see the corpus README for provenance. */
object Draft03CorpusSuite extends SimpleIOSuite {

  /** The corpus files this suite reads, by their names in the corpus directory. */
  enum CorpusFile(val name: String) {
    case Vectors extends CorpusFile("vectors.tsv")
    case Expected extends CorpusFile("expected.tsv")
    case Additional extends CorpusFile("additional.tsv")
    case AdditionalResults extends CorpusFile("additional-results.tsv")
    case Helpers extends CorpusFile("helpers.tsv")
    case HelperResults extends CorpusFile("helper-results.tsv")
  }

  /** A corpus line this suite cannot read, by file and 0-based line: the corpus is not what the suite was written for. */
  final case class CorpusViolation(file: CorpusFile, line: Int) extends RuntimeException {
    override def getMessage: String = s"${file.name} line $line"
  }

  /** A verification row's input: bytes, or the oracle's null pointer. */
  enum Cell {
    case Bytes(value: ByteVector)
    case Null
  }

  final case class Row(id: String, publicKey: Cell, proof: Cell, alpha: Cell)

  /** The oracle's verdict on a row, as its result files write it (`VALID:<beta>`, `INVALID`, `MALFORMED`). */
  enum Verdict {
    case Valid(beta: ByteVector)
    case Invalid, Malformed
  }

  /** The oracle helper's intermediate steps, by the tag its rows carry. */
  enum Step(val tag: String) {
    case Decode extends Step("d")
    case Uniform extends Step("u")
    case Equation extends Step("e")
    case Transcript extends Step("t")
  }

  final case class HelperRow(id: String, step: Step, inputs: Vector[ByteVector])

  /** A helper's result: a decoded point (small order or not), bytes, or `INVALID`. */
  enum StepResult {
    case Small(point: ByteVector)
    case PointOf(point: ByteVector)
    case Bytes(value: ByteVector)
    case Invalid
  }

  private val dir = Paths.get("docs", "test-vectors", "vrf", "draft03-corpus")
  private def raw(name:  String): Array[Byte] = Files.readAllBytes(dir.resolve(name))
  private def cols(line: String): Vector[String] = line.split("\t", -1).toVector

  /** Each line of `file` parsed, or the suite fails naming the first line it cannot read. */
  private def read[A](file: CorpusFile)(parse: Vector[String] => Option[A]): Vector[A] =
    new String(raw(file.name), UTF_8).linesIterator.toVector.zipWithIndex.traverse {
      case (line, i) => parse(cols(line)).toRight(CorpusViolation(file, i))
    }.toTry.get

  private def bytes(cell: String): Option[ByteVector] = ByteVector.fromHex(cell)

  private def rows(file: CorpusFile): Vector[Row] = read(file) {
    case Vector(id, pk, proof, alpha) =>
      def cell(c: String) = if (c == "NULL") Some(Cell.Null) else bytes(c).map(Cell.Bytes(_))
      (cell(pk), cell(proof), cell(alpha)).mapN(Row(id, _, _, _))
    case _ => None
  }

  private def verdicts(file: CorpusFile): Vector[(String, Verdict)] = read(file) {
    case Vector(id, "INVALID")                           => Some(id -> Verdict.Invalid)
    case Vector(id, "MALFORMED")                         => Some(id -> Verdict.Malformed)
    case Vector(id, valid) if valid.startsWith("VALID:") => bytes(valid.stripPrefix("VALID:")).map(b => id -> Verdict.Valid(b))
    case _                                               => None
  }

  /** `NULL` cells are the oracle's null-pointer envelopes; a typed API cannot receive null, so they are malformed. */
  /** The verifier's whole result on a row, or none for a row it is never called on (a `NULL` among its cells). */
  private def verified(row: Row): Option[Either[VrfError, VrfOutput[EcVrfDraft03]]] = (row.publicKey, row.proof, row.alpha) match {
    case (Cell.Bytes(pk), Cell.Bytes(proof), Cell.Bytes(alpha))    => Some(Vrf.draft03.verifyBytes(pk, alpha, proof))
    case (Cell.Null, _, _) | (_, Cell.Null, _) | (_, _, Cell.Null) => None
  }

  private def outcome(row: Row): Verdict = verified(row).fold(Verdict.Malformed) {
    case Right(beta)                       => Verdict.Valid(beta.bytes)
    case Left(VrfError.Malformed(_, _, _)) => Verdict.Malformed
    case Left(
          VrfError.InvalidPublicKey | VrfError.SmallOrderPublicKey | VrfError.InvalidGamma | VrfError.NonCanonicalScalar |
          VrfError.ChallengeMismatch | VrfError.KeyMismatch | VrfError.HashToCurveFailed(_)
        ) =>
      Verdict.Invalid
  }

  test("corpus files match their recorded SHA-256 sums") {
    cats.effect.IO(new String(raw("SHA256SUMS"), UTF_8).linesIterator.toVector).map { sums =>
      expect
        .same(6, sums.size)
        .and(sums.foldMap { l =>
          val Array(sum, name) = l.split("  ", 2)
          expect.same(sum, Hasher[Sha256].digest(ByteVector.view(raw(name))).hex)
        })
        .and(expect.same(CorpusFile.values.map(_.name).toSet, sums.map(_.split("  ", 2)(1)).toSet))
    }
  }

  private def isNull(c: Cell): Boolean = c match {
    case Cell.Null     => true
    case Cell.Bytes(_) => false
  }

  /**
   * The rows the verifier is never called on, a `NULL` among their cells, and the oracle's verdict on them; every other
   * row is verified.
   */
  private def replay(
    name:         String,
    rowsFile:     CorpusFile,
    expectedFile: CorpusFile,
    count:        Int,
    valid:        Int,
    malformed:    Int,
    unverified:   Vector[String],
    refusals:     Vector[(String, VrfError)],
    built:        Vector[(String, Mutation)],
    builtCount:   Int
  ) =
    test(s"$name: $count oracle verdicts") {
      cats.effect.IO((rows(rowsFile), verdicts(expectedFile))).map {
        case (rs, expected) =>
          val actual = rs.map(r => r.id -> outcome(r))
          val mismatches = actual.zip(expected).filter { case (a, e) => a != e }
          val nulls = rs.filter(r => isNull(r.publicKey) || isNull(r.proof) || isNull(r.alpha)).map(_.id)
          val malformedRows = rs.filter(r => verified(r).exists(_.left.exists(_.kind == VrfErrorKind.Malformed)))
          val byId = rs.map(r => r.id -> r).toMap
          def refusal(id: String) = byId.get(id).flatMap(verified).flatMap(_.left.toOption)
          expect
            .same(built.map { case (id, m) => id -> Some(m.refusal) }, built.map { case (id, _) => id -> refusal(id) })
            .and(expect.same(builtCount, built.map(_._1).distinct.size))
            .and(expect.same(unverified, nulls))
            .and(
              expect.same(
                refusals,
                malformedRows.map(r => r.id -> verified(r).flatMap(_.left.toOption)).collect { case (id, Some(e)) => id -> e }
              )
            )
            .and(expect.same(unverified.map(_ -> Verdict.Malformed), expected.filter { case (id, _) => unverified.contains(id) }))
            .and(expect.same(count, rs.size))
            .and(expect.same(count, expected.size))
            .and(expect.same(count, rs.map(_.id).distinct.size))
            .and(expect.same(valid, expected.count { case (_, Verdict.Valid(_)) => true; case _ => false }))
            .and(expect.same(malformed, expected.count(_._2 == Verdict.Malformed)))
            .and(expect(mismatches.isEmpty, s"${mismatches.size} mismatches, first: ${mismatches.take(3).mkString("; ")}"))
      }
    }

  replay(
    "original corpus",
    CorpusFile.Vectors,
    CorpusFile.Expected,
    2048,
    3,
    27,
    Vector("v0", "v1", "v2").flatMap(v => Vector(s"$v-pk-null", s"$v-proof-null", s"$v-alpha-null")),
    // the verified malformed rows: each base vector's key and proof cut and extended by a byte, and emptied
    for {
      v                      <- Vector("v0", "v1", "v2")
      (part, subject, width) <- Vector(("pk", Subject.PublicKey(Vrf.Suite.Draft03), 32L), ("proof", Subject.Proof(Vrf.Suite.Draft03), 80L))
      n                      <- Vector(0L, width - 1, width + 1)
    } yield s"$v-$part-length-$n" -> VrfError.Malformed(subject, width, n),
    built("", Mutation.rerunnable),
    86
  )
  replay(
    "additional corpus",
    CorpusFile.Additional,
    CorpusFile.AdditionalResults,
    2338,
    3,
    0,
    Vector.empty,
    Vector.empty,
    built("rerun-", Mutation.rerunnable) ++ built("", _ => Mutation.boundaries),
    107
  )

  /** A key's or Gamma's special encoding: a small-order point decodes, a non-canonical y does not. */
  enum Encoding(val name: String, val decodes: Boolean) {
    case Zero extends Encoding("zero", true)
    case Identity extends Encoding("identity", true)
    case MinusOne extends Encoding("minus-one", true)
    case NegativeZero extends Encoding("negative-zero", true)
    case P extends Encoding("p", false)
    case PPlusOne extends Encoding("p-plus-one", false)
  }

  /**
   * How an invalid row was built from a base vector, and the refusal that follows from it apart from the verifier: a
   * key's or Gamma's special encoding, `s + kL`, another or a truncated message, or `s` set to a boundary value. The
   * oracle records only "invalid" for these; rows built by flipping bits are pinned by that verdict alone.
   */
  enum Mutation {
    case PublicKey(encoding: Encoding)
    case Gamma(encoding: Encoding)
    case SPlus(k: Int)
    case WrongMessage, TruncatedMessage
    case ScalarBoundary(s: BigInt)

    def name: String = this match {
      case PublicKey(e)      => s"pk-${e.name}"
      case Gamma(e)          => s"gamma-${e.name}"
      case SPlus(k)          => s"s-plus-${k}L"
      case WrongMessage      => "wrong-message"
      case TruncatedMessage  => "truncated-message"
      case ScalarBoundary(s) => s"scalar-boundary-$s"
    }

    def refusal: VrfError = this match {
      case PublicKey(e) if e.decodes       => VrfError.SmallOrderPublicKey
      case PublicKey(_)                    => VrfError.InvalidPublicKey
      case Gamma(e) if e.decodes           => VrfError.ChallengeMismatch
      case Gamma(_)                        => VrfError.InvalidGamma
      case SPlus(_)                        => VrfError.NonCanonicalScalar
      case WrongMessage | TruncatedMessage => VrfError.ChallengeMismatch
      case ScalarBoundary(s) if s >= Order => VrfError.NonCanonicalScalar
      case ScalarBoundary(_)               => VrfError.ChallengeMismatch
    }
  }

  /** The order L of the prime-order subgroup, as RFC 8032 writes it. */
  private lazy val Order: BigInt = (BigInt(1) << 252) + BigInt("27742317777372353535851937790883648493")

  object Mutation {

    /** Built from each base vector; a message is truncated only where the base message is not empty. */
    def rerunnable(base: Base): Vector[Mutation] =
      Encoding.values.toVector.map(PublicKey(_)) ++ Encoding.values.toVector.map(Gamma(_)) ++ (1 to 15).map(SPlus(_)) ++
      Vector(WrongMessage) ++ Option.unless(base.emptyMessage)(TruncatedMessage).toVector

    /** `s` at 0, 1, 2^252 - 1, L - 1, L, L + 1 and 2^256 - 1. */
    def boundaries: Vector[Mutation] =
      Vector(BigInt(0), BigInt(1), (BigInt(1) << 252) - 1, Order - 1, Order, Order + 1, (BigInt(1) << 256) - 1).map(ScalarBoundary(_))
  }

  /** The corpus's base vectors: RFC 8032's first three, the first with an empty message. */
  enum Base(val name: String, val emptyMessage: Boolean) {
    case V0 extends Base("v0", true)
    case V1 extends Base("v1", false)
    case V2 extends Base("v2", false)
  }

  /** The rows built from each base vector by `mutations`, by their ids in the corpus. */
  private def built(prefix: String, mutations: Base => Vector[Mutation]): Vector[(String, Mutation)] =
    Base.values.toVector.flatMap(b => mutations(b).map(m => s"$prefix${b.name}-${m.name}" -> m))

  private val profile = Vrf.Draft03Profile
  private def b(pt: Point) = Curve25519Maps.bytes(pt)

  private def helperRows: Vector[HelperRow] = read(CorpusFile.Helpers) {
    case id +: tag +: inputs => (Step.values.find(_.tag == tag), inputs.traverse(bytes)).mapN(HelperRow(id, _, _))
    case _                   => None
  }

  private def stepResults: Vector[(String, StepResult)] = read(CorpusFile.HelperResults) {
    case Vector(id, "INVALID") => Some(id -> StepResult.Invalid)
    case Vector(id, result) =>
      val parsed =
        if (result.startsWith("SMALL:")) bytes(result.stripPrefix("SMALL:")).map(StepResult.Small(_))
        else if (result.startsWith("POINT:")) bytes(result.stripPrefix("POINT:")).map(StepResult.PointOf(_))
        else bytes(result).map(StepResult.Bytes(_))
      parsed.map(id -> _)
    case _ => None
  }

  /** The four helper steps, evaluated with the production functions; a row of the wrong arity for its step is unread. */
  private def helper(row: HelperRow): Option[StepResult] = row.step match {
    case Step.Decode     => one(row.inputs).map(decode)
    case Step.Uniform    => one(row.inputs).map(uniform)
    case Step.Equation   => four(row.inputs).map(equation)
    case Step.Transcript => three(row.inputs).map(transcript)
  }

  private def one(inputs: Vector[ByteVector]): Option[ByteVector] = inputs match { case Vector(a) => Some(a); case _ => None }
  private def three(inputs: Vector[ByteVector]): Option[(ByteVector, ByteVector, ByteVector)] =
    inputs match { case Vector(a, b, c) => Some((a, b, c)); case _ => None }
  private def four(inputs: Vector[ByteVector]): Option[(ByteVector, ByteVector, ByteVector, ByteVector)] =
    inputs match { case Vector(a, b, c, d) => Some((a, b, c, d)); case _ => None }

  private def decode(in: ByteVector): StepResult =
    Curve25519Maps
      .decodeDraft03(in)
      .fold(StepResult.Invalid)(p => if (Curve25519Maps.isSmallOrder(p)) StepResult.Small(b(p)) else StepResult.PointOf(b(p)))

  private def uniform(in: ByteVector): StepResult =
    Curve25519Maps.fromUniformDraft03(in).fold(StepResult.Invalid)(p => StepResult.Bytes(b(p)))

  private def equation(inputs: (ByteVector, ByteVector, ByteVector, ByteVector)): StepResult = {
    val (in, q, c, s) = inputs
    (Curve25519Maps.decodeDraft03(in), Curve25519Maps.decodeDraft03(q))
      .mapN((p, q) => StepResult.Bytes(b(profile.equation(p, q, Vrf.scalar16(c), Scalar.fromBytesModOrder(s.toArray)))))
      .getOrElse(StepResult.Invalid)
  }

  private def transcript(inputs: (ByteVector, ByteVector, ByteVector)): StepResult = {
    val (in, pi, alpha) = inputs
    val (gb, cb, sb) = (pi.take(32), pi.slice(32, 48), pi.drop(48))
    (for {
      y     <- Curve25519Maps.decodeDraft03(in).filterNot(Curve25519Maps.isSmallOrder)
      gamma <- Curve25519Maps.decodeDraft03(gb)
      s     <- Option.when(Curve25519Maps.le(sb) < Curve25519Maps.L)(Scalar.fromBytesModOrder(sb.toArray))
      h     <- Curve25519Maps.hashToCurveDraft03(b(y), alpha)
      u = profile.equation(y, Point.Basepoint, Vrf.scalar16(cb), s)
      v = profile.equation(gamma, h, Vrf.scalar16(cb), s)
    } yield
      StepResult.Bytes(
        b(h) ++ b(u) ++ b(v) ++ profile.challenge(in, b(h), gb, b(u), b(v)) ++
        Hasher[xyz.kd5ujc.core.hash.Sha512].digest(ByteVector(0x04, 0x03) ++ b(gamma.multiplyByCofactor())).bytes
      )).getOrElse(StepResult.Invalid)
  }

  List(Step.Decode -> 612, Step.Uniform -> 519, Step.Equation -> 240, Step.Transcript -> 2055).foreach {
    case (step, count) =>
      test(s"helper '${step.tag}': $count intermediate-step comparisons") {
        cats.effect.IO((helperRows, stepResults)).map {
          case (all, expected) =>
            val rows = all.zip(expected).filter { case (r, _) => r.step == step }
            val mismatches = rows.filter { case (r, (id, e)) => r.id != id || !helper(r).contains(e) }
            expect
              .same(3426, all.size)
              .and(expect.same(3426, expected.size))
              .and(expect.same(count, rows.size))
              .and(expect(mismatches.isEmpty, s"${mismatches.size} mismatches, first: ${mismatches.take(2).mkString("; ")}"))
        }
      }
  }
}
