package xyz.kd5ujc.jlvm.difffuzz

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.Files

import cats.effect.{IO, Resource}
import cats.syntax.all._

import scala.concurrent.duration._

import xyz.kd5ujc.core.canonical.{BuiltValues, CanonicalJson, DecodeFailure, DecodeReason, Preview, TextPattern}
import xyz.kd5ujc.core.circe.CanonicalCirce
import xyz.kd5ujc.jlvm.{CryptoOps, Jlvm, JlvmErrorKind, JlvmVectors, Op}
import xyz.kd5ujc.models.codec_errors.PathSegment
import xyz.kd5ujc.models.{codec_errors => codecViews, jlvm_errors => views, jlvm_vectors => vectorModel}
import xyz.kd5ujc.test.fixtureAt

import io.circe.Json
import scodec.bits.ByteVector
import weaver.IOSuite

/**
 * The differential harness's own soundness (tools/difffuzz/README.md): the reference's records are the vectors' rows, a
 * seed gives the same cases every time, cases and records cross the transport unchanged and a record with anything more
 * or less is refused, every operation is generated at the root, and the reference keeps its metering rules at the
 * limits the generator places.
 */
object DiffFuzzSuite extends IOSuite {

  final case class Res(jlvm: Jlvm, trace: Trace, corpus: Corpus, rows: Map[String, (Json, BigInt)]) {
    def attempt(c:   FuzzCase): Either[Fault, Record] = Evaluate.record(jlvm, c).leftMap(Fault.Evaluation(_))
    def reference(c: FuzzCase): Record = attempt(c).fold(e => throw Fault.Failure(e), identity)
    def generator: Generator = new Generator(corpus, attempt)
  }

  private val rows: IO[Map[String, (Json, BigInt)]] =
    IO.blocking(new String(Files.readAllBytes(JlvmVectors.path), UTF_8))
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

  def sharedResource: Resource[IO, Res] =
    Resource.eval((Jlvm.reference[IO], CryptoOps.reference[IO].map(new Trace(_)), Corpus.load, rows).mapN(Res.apply))

  private val seed = 20261109L

  pureTest("a fault message cannot masquerade as the deadline") {
    val fault = Fault.ReferenceThrew(new IllegalStateException("cut off by the run's deadline"))
    val failed = Replies(Left(fault), Vector(Peer.Rust -> Left(fault)))
    val late = Replies(Left(fault), Vector(Peer.Rust -> Left(Fault.Transport(Child.Error.Deadline))))
    val stopped = Child.Error.CutOff(None, Child.Writing.Cut(new java.io.IOException("Broken pipe")))
    expect(!failed.late, "a reference exception remains a fault")
      .and(expect(Replies(Left(fault), Vector(Peer.Rust -> Left(Fault.Transport(stopped)))).late, "so is the case the deadline stopped on"))
      .and(expect(late.late, "the typed deadline marks an unanswered case"))
      .and(
        expect
          .same(Set(Diff("scala", Field.Fault)), DiffFuzz.signature(FuzzCase("x", FuzzCase.Source.Surface("1"), "null"), failed, _ => None))
      )
  }

  test("a position in JSON text is counted as each runner counts it: UTF-16 units in TypeScript, UTF-8 bytes in Rust") { res =>
    // a number refused in the data is the data's reason; in the program's surface, the canonical reader's
    def number(offset: Long): Record.Outcome =
      Record.Outcome.Error(
        views.JlvmError.Malformed(views.JlvmMalformedReason.Data(codecViews.CanonicalError.InvalidNumber(Some(2L), Some(offset), None)))
      )
    def inProgram(offset: Long): Record.Outcome =
      Record.Outcome.Error(
        views.JlvmError.Malformed(
          views.JlvmMalformedReason.Canonical(codecViews.CanonicalError.InvalidNumber(Some(2L), Some(offset), None))
        )
      )
    def offsets(c: FuzzCase): (Record.Outcome, Record.Outcome, Record.Outcome) = {
      val r = res.reference(c)
      (r.outcome, Evaluate.measured(c, Peer.Ts.units, r).outcome, Evaluate.measured(c, Peer.Rust.units, r).outcome)
    }
    def data(text: String) = FuzzCase("x", FuzzCase.Source.Surface("1"), text)
    // a two-byte character, one unit; a character past the BMP, two units and four bytes; in the program's surface
    IO.delay {
      expect
        .same((number(5), number(5), number(6)), offsets(data("{\"\u00e9\":01}")))
        .and(expect.same((number(6), number(6), number(8)), offsets(data("{\"\ud83d\ude00\":01}"))))
        .and(
          expect
            .same(
              (inProgram(12), inProgram(12), inProgram(13)),
              offsets(FuzzCase("x", FuzzCase.Source.Surface("{\"cat\":[\"\u00e9\",01]}"), "null"))
            )
        )
        // after ASCII the counts agree
        .and(expect.same((number(5), number(5), number(5)), offsets(data("{\"a\":01}"))))
    }
  }

  pureTest("transport source ambiguity retains which source fields were supplied") {
    val both = """{"name":"x","program":"31","form":"01","data":"6e756c6c"}"""
    val neither = """{"name":"x","data":"6e756c6c"}"""
    expect
      .same(Left(WireError.SourceChoice("x", true, true)), FuzzCase.fromTransport(both))
      .and(expect.same(Left(WireError.SourceChoice("x", false, false)), FuzzCase.fromTransport(neither)))
  }

  pureTest("wire outcomes carry the whole typed error and refuse an unknown kind or site with the codec's refusal") {
    def row(outcome: String) = s"""{"name":"x","outcome":$outcome,"gasUsed":1}"""
    val typed = Record(
      "x",
      None,
      Record.Outcome.Error(views.JlvmError.Arithmetic(Op.Div, views.JlvmArithmeticReason.DivisionByZero)),
      1L
    )
    expect
      .same(Right(typed), Record.fromLine(row("""{"error":{"kind":"Arithmetic","op":"/","reason":{"kind":"DivisionByZero"}}}""")))
      .and(
        expect.same(
          Left(
            WireError.Decode(
              DecodeFailure(List(PathSegment.Key(Preview.of("kind"))), DecodeReason.UnknownTextAlternative(Preview.of("unknown")))
            )
          ),
          Record.fromLine(row("""{"error":{"kind":"unknown"}}"""))
        )
      )
      .and(
        expect.same(
          Left(
            WireError.Decode(
              DecodeFailure(List(PathSegment.Key(Preview.of("op"))), DecodeReason.UnknownTextAlternative(Preview.of("unknown")))
            )
          ),
          Record.fromLine(row("""{"error":{"kind":"Arithmetic","op":"unknown","reason":{"kind":"DivisionByZero"}}}"""))
        )
      )
      .and(
        expect.same(
          Left(WireError.Keys(Set("error"), Set.empty, Set("error", "op"))),
          Record.fromLine(row("""{"error":{"kind":"Limit"},"op":"/"}"""))
        )
      )
  }

  pureTest("typed outcome bytes cannot normalize away a wire discrepancy") {
    def row(hex: String) = s"""{"name":"x","outcome":{"cbor":"$hex"},"gasUsed":1}"""
    expect
      .same(Left(WireError.InvalidHex(Preview.of("zz"))), Record.fromLine(row("zz")))
      .and(expect.same(Left(WireError.NonCanonicalHex(Preview.of("F4"))), Record.fromLine(row("F4"))))
      .and(
        expect.same(Right(Record("x", None, Record.Outcome.Value(ByteVector(0xf4)), 1L)), Record.fromLine(row("f4")))
      )
  }

  pureTest("a case is kept from the model by the size of what it holds alone, never by what the reference makes of it") {
    def form(bytes: Long) = FuzzCase("x", FuzzCase.Source.Form(ByteVector.low(bytes)), "null")
    val text = FuzzCase("x", FuzzCase.Source.Surface("1"), "null")
    val long = Some(Exclusion.LongEncoding)
    expect
      .same(List(None, long), List(form(65536), form(65537)).map(Exclusion.of))
      .and(expect.same(List(None, long), List(65536L, 65537L).map(n => Exclusion.of(text.copy(dataCbor = Some(ByteVector.low(n)))))))
      .and(expect.same(None, Exclusion.of(text.copy(data = "1" * 70000, gasLimit = Some(1L << 40)))))
  }

  test("every vector case is given to the model, and these alone cost more than it runs a case to") { res =>
    IO {
      val raised = res.corpus.all.filter(_.gasLimit.exists(_ > CapRecord.Cap))
      val (over, within) = raised.partition(c => res.rows.get(c.name).exists(_._2 > BigInt(CapRecord.Cap)))
      expect
        .same(Vector.empty, res.corpus.all.filter(Exclusion.of(_).nonEmpty).map(_.name))
        .and(expect.same((31, 7), (over.size, within.size)))
        // a limit past the default is no cost past it: these seven end within it, the bounds of the limit's range
        .and(
          expect.same(
            List(
              ("dilf4s gas limit: 2^53 - 1, the largest, is metered like any other", BigInt(3091)),
              ("dilf4s gas limit: 2^53 is Limit before the program is compiled", BigInt(0)),
              ("dilf4s gas limit: 2^53 is Limit before the program is read: an encoding cut short", BigInt(0)),
              ("dilf4s gas limit: 2^53 is Limit, with no gas used", BigInt(0)),
              ("dilf4s gas limit: a binding that is not JSON is Malformed, even at 2^53", BigInt(0)),
              ("reason: a gas limit of 2^54 - 1 is Limit GasRange by its exact 54 bits", BigInt(0)),
              ("reason: a gas limit of 2^63 - 1 is Limit GasRange by its exact 63 bits", BigInt(0))
            ),
            within.flatMap(c => res.rows.get(c.name).map(c.name -> _._2)).toList.sorted
          )
        )
    }
  }

  pureTest("a case the model says costs over 2^24 gas is a mismatch unless the reference's gas is, under a limit past it") {
    val cap = 1L << 24
    def reference(gas: Long) = Right(Record("x", Some("01"), Record.Outcome.Value(ByteVector(1)), gas))
    def of(gas: Long, limit: Option[Long], reply: CapRecord = CapRecord("x", Some("01"), cap)) =
      ModelVerdict.of(None, limit, reference(gas), ModelReply.OverCap(reply))
    def differs(fields: Field*) = ModelVerdict(fields.map(Diff("lean", _)).toSet, None)
    expect
      .same(differs(), of(cap + 1, Some(cap * 2)))
      // the reference says it ended within the cap, at it or far under it
      .and(expect.same(differs(Field.Gas), of(cap, Some(cap * 2))))
      .and(expect.same(differs(Field.Gas), of(0L, Some(cap * 2))))
      // no case with the default limit, at the cap or under it, costs over the cap: it is out of gas
      .and(expect.same(differs(Field.Outcome), of(cap + 1, None)))
      .and(expect.same(differs(Field.Outcome), of(cap + 1, Some(cap))))
      .and(expect.same(differs(Field.Outcome), of(cap + 1, Some(cap * 2), CapRecord("x", Some("01"), cap - 1))))
      .and(expect.same(differs(Field.Program), of(cap + 1, Some(cap * 2), CapRecord("x", None, cap))))
      .and(
        expect.same(
          ModelVerdict(Set(Diff("scala", Field.Fault)), None),
          ModelVerdict.of(None, Some(cap * 2), Left(Fault.MissingReply), ModelReply.OverCap(CapRecord("x", None, cap)))
        )
      )
  }

  pureTest("the model alone may say a case costs over its cap, and says it strictly") {
    val line = """{"name":"x","program":"01","overCap":16777216}"""
    val ended = """{"name":"x","outcome":{"cbor":"01"},"gasUsed":1}"""
    val required = Set("name", "outcome", "gasUsed")
    expect
      .same(Right(Left(CapRecord("x", Some("01"), 1L << 24))), CapRecord.fromModel(line))
      .and(expect.same(Record.fromLine(ended).map(Right(_)), CapRecord.fromModel(ended)))
      .and(expect.same(Left(WireError.Keys(required, Set("program"), Set("name", "program", "overCap"))), Record.fromLine(line)))
      .and(
        expect.same(
          Left(WireError.Keys(Set("name", "overCap"), Set("program"), Set("name", "overCap", "gasUsed"))),
          CapRecord.fromModel("""{"name":"x","overCap":16777216,"gasUsed":1}""")
        )
      )
      .and(
        expect.same(
          Left(WireError.Null(Vector(PathSegment.Key(Preview.of("overCap"))))),
          CapRecord.fromModel("""{"name":"x","overCap":null}""")
        )
      )
  }

  test("a known difference is one call's exact arguments and both sides' exact errors, and excuses nothing but the outcome") { res =>
    import views.JlvmError.{Arity, Domain}
    import xyz.kd5ujc.models.proofs_errors.TrieKeyReason
    def surface(program: String) = FuzzCase("x", FuzzCase.Source.Surface(program), "null")
    def verdict(program: String, model: views.JlvmError, extraGas: Long = 0L): ModelVerdict = {
      val c = surface(program)
      val record = res.reference(c)
      val reply = record.copy(outcome = Record.Outcome.Error(model), gasUsed = record.gasUsed + extraGas)
      ModelVerdict.of(res.trace.refused(c), None, Right(record), ModelReply.Answered(reply))
    }
    def merkle(op: Op, n:      Long) = Arity(op, views.JlvmArgumentCount.Between(3L, 4L), n)
    def mode(op:   Op, reason: TrieKeyReason) = Domain(op, views.JlvmDomainReason.TrieMode(reason))
    val poseidon = Arity(Op.Poseidon, views.JlvmArgumentCount.Between(1L, 4L), 0L)
    val (fixed, variable) = (TrieKeyReason.FixedWidth(1024L), TrieKeyReason.VariableWidth(65535L))
    val head = s"""{"object":{"root":"0x${"00" * 32}","size":1}}"""
    val short = """{"object":{"root":"0x00","size":1}}"""
    def trie(op: Op, width: String, more: String = "") = s"""{"${op.wire}":[{"object":{$width}},"0x","0x",1,1$more]}"""
    val known = List(
      (KnownDifference.PoseidonEmptyArray, """{"poseidon":[[]]}""", poseidon),
      // the arguments are the call's own: read from a binding, and in a callback after a call that succeeds
      (KnownDifference.PoseidonEmptyArray, """{"let":[[["a",[]]],{"poseidon":[{"var":"$a"}]}]}""", poseidon),
      (
        KnownDifference.PoseidonEmptyArray,
        s"""{"map":[{"literal":[["0x${"00" * 32}"],[]]},{"poseidon":[{"var":"$$current"}]}]}""",
        poseidon
      ),
      (KnownDifference.MerkleArguments, s"""{"merkle_verify":[$head,1,2,3,4]}""", merkle(Op.MerkleVerify, 5L)),
      (KnownDifference.MerkleArguments, """{"merkle_verify":[null,1,2,3,4,5]}""", merkle(Op.MerkleVerify, 6L)),
      (KnownDifference.MerkleArguments, s"""{"merkle_verify":[$short,1,2,3,4]}""", merkle(Op.MerkleVerify, 5L)),
      (KnownDifference.MerkleArguments, s"""{"merkle_consistency_verify":[$head,7,2,3,4]}""", merkle(Op.MerkleConsistencyVerify, 5L)),
      (KnownDifference.TrieModeWidth, trie(Op.TrieVerify, "\"fixed\":4294967296"), mode(Op.TrieVerify, fixed)),
      (KnownDifference.TrieModeWidth, trie(Op.TriePrefixVerify, "\"variable\":-2147483649"), mode(Op.TriePrefixVerify, variable)),
      (KnownDifference.TrieModeWidth, trie(Op.TrieRangeVerify, "\"fixed\":2147483648", ",1"), mode(Op.TrieRangeVerify, fixed))
    )
    // each differs from a known difference in one thing: a payload, a variant, an operation or an argument
    val unknown = List(
      ("a count", """{"poseidon":[[]]}""", poseidon.copy(actual = 1L)),
      ("a bound", """{"poseidon":[[]]}""", poseidon.copy(expected = views.JlvmArgumentCount.Between(1L, 5L))),
      ("an array that is not empty", """{"poseidon":[[[]]]}""", poseidon),
      ("two arguments", """{"poseidon":[[],1]}""", poseidon),
      ("another count than the call's", s"""{"merkle_verify":[$head,1,2,3,4]}""", merkle(Op.MerkleVerify, 6L)),
      ("another operation", s"""{"merkle_verify":[$head,1,2,3,4]}""", merkle(Op.MerkleConsistencyVerify, 5L)),
      ("four arguments", s"""{"merkle_verify":[$head,1,2,3]}""", merkle(Op.MerkleVerify, 5L)),
      (
        "8192 where the model gives 1024",
        trie(Op.TrieVerify, "\"fixed\":4294967296"),
        mode(Op.TrieVerify, TrieKeyReason.FixedWidth(8192L))
      ),
      ("the other variant", trie(Op.TrieVerify, "\"fixed\":4294967296"), mode(Op.TrieVerify, variable)),
      ("another trie operation", trie(Op.TrieVerify, "\"fixed\":4294967296"), mode(Op.TriePrefixVerify, fixed)),
      ("a mode of another shape", trie(Op.TrieVerify, "\"fixed\":0.5"), mode(Op.TrieVerify, fixed)),
      ("a mode of two widths", trie(Op.TrieVerify, "\"fixed\":4294967296,\"variable\":1"), mode(Op.TrieVerify, fixed))
    )
    IO {
      val explained = known.foldLeft(success) {
        case (acc, (difference, program, error)) =>
          acc
            .and(expect.same(ModelVerdict(Set.empty, Some(difference)), verdict(program, error)))
            .and(expect.same(ModelVerdict(Set(Diff("lean", Field.Gas)), Some(difference)), verdict(program, error, extraGas = 1L)))
      }
      val refused = unknown.foldLeft(explained) {
        case (acc, (what, program, error)) =>
          val v = verdict(program, error)
          acc.and(expect(v == ModelVerdict(Set(Diff("lean", Field.Outcome)), None), s"$what: $v"))
      }
      // the reference's side is held to its own error too: the model's, right, against another refusal of the same call
      val c = surface("""{"poseidon":[[]]}""")
      val right = res.reference(c)
      val other = right.copy(outcome = Record.Outcome.Error(poseidon.copy(actual = 9L)))
      refused
        .and(
          expect.same(
            ModelVerdict(Set(Diff("lean", Field.Outcome)), None),
            ModelVerdict
              .of(res.trace.refused(c), None, Right(other), ModelReply.Answered(right.copy(outcome = Record.Outcome.Error(poseidon))))
          )
        )
        .and(expect.same(Set.empty[KnownDifference], KnownDifference.values.toSet -- known.map(_._1)))
    }
  }

  test("a Merkle call's heads are refused as the specification says, whatever the reference's own code does") { res =>
    import views.JlvmError.{Crypto, Domain, Type}
    import views.{JlvmCryptoCause, JlvmCryptoReason, JlvmRole, JlvmTreeHead, JlvmTypeReason}
    import xyz.kd5ujc.models.codec_errors.ValueKind
    import xyz.kd5ujc.models.hash_errors.{HashAlgorithm, HashError}
    val root = s""""0x${"00" * 32}""""
    def head(members: String) = s"""{"object":{$members}}"""
    val good = head(s""""root":$root,"size":1""")
    // each way a head is refused: the program of one, and what refuses it as `which` of `op`'s
    val refusals: List[(String, (Op, JlvmTreeHead) => views.JlvmError)] = List(
      "null"                                   -> ((op, which) => Crypto(op, JlvmCryptoReason.TreeHead(which), None)),
      head(s""""root":$root""")                -> ((op, which) => Crypto(op, JlvmCryptoReason.TreeHead(which), None)),
      head(s""""root":$root,"sise":1""")       -> ((op, which) => Crypto(op, JlvmCryptoReason.TreeHead(which), None)),
      head(s""""root":$root,"size":1,"x":1""") -> ((op, which) => Crypto(op, JlvmCryptoReason.TreeHead(which), None)),
      head(""""root":"a","size":-1""") -> ((op, which) =>
        Type(op, JlvmTypeReason.Expected(Vector(ValueKind.Bytes), ValueKind.Text, JlvmRole.HeadRoot(which)))
      ),
      head(""""root":"0x0102","size":-1""") -> ((op, which) =>
        Crypto(
          op,
          JlvmCryptoReason.Refused(JlvmRole.HeadRoot(which)),
          Some(JlvmCryptoCause.Hash(HashError.InvalidLength(HashAlgorithm.Sha256, 32L, 2L)))
        )
      ),
      head(s""""root":$root,"size":-1""")                  -> ((op, which) => Crypto(op, JlvmCryptoReason.TreeSize(which), None)),
      head(s""""root":$root,"size":9223372036854775808""") -> ((op, which) => Crypto(op, JlvmCryptoReason.TreeSize(which), None)),
      head(s""""root":$root,"size":0.5""")                 -> ((op, which) => Crypto(op, JlvmCryptoReason.TreeSize(which), None))
    )
    val profile = (op: Op) => Domain(op, views.JlvmDomainReason.MerkleProfile)
    val (verify, consistent) = (Op.MerkleVerify, Op.MerkleConsistencyVerify)
    val calls: List[(Op, String, views.JlvmError)] =
      refusals.flatMap {
        case (bad, error) =>
          List(
            (verify, s"$bad,1,2,3,4", error(verify, JlvmTreeHead.Head)),
            (consistent, s"$bad,null,2,3,4", error(consistent, JlvmTreeHead.OldHead)),
            (consistent, s"$good,$bad,2,3,4", error(consistent, JlvmTreeHead.NewHead))
          )
      } ++ List(
        (verify, s"$good,1,2,\"rfc6962\",4", profile(verify)),
        (verify, s"""${head(s""""root":$root,"size":9223372036854775807""")},1,2,3,4""", profile(verify)),
        (consistent, s"$good,$good,2,3,4", profile(consistent))
      )
    IO(calls.foldLeft(expect.same(30, calls.size)) {
      case (acc, (op, args, error)) =>
        val c = FuzzCase("x", FuzzCase.Source.Surface(s"""{"${op.wire}":[$args]}"""), "null")
        val record = res.reference(c)
        val model = record.copy(outcome = Record.Outcome.Error(views.JlvmError.Arity(op, views.JlvmArgumentCount.Between(3L, 4L), 5L)))
        def verdict(reference: views.JlvmError) = ModelVerdict.of(
          res.trace.refused(c),
          None,
          Right(record.copy(outcome = Record.Outcome.Error(reference))),
          ModelReply.Answered(model)
        )
        val others =
          (refusals.map(_._2(op, JlvmTreeHead.Head)) ++ refusals.map(_._2(op, JlvmTreeHead.OldHead)) :+ profile(op)).filter(_ != error)
        // the reference gives this refusal, and had it given any other the difference would be a mismatch
        others.foldLeft(
          acc
            .and(expect.same(Record.Outcome.Error(error), record.outcome))
            .and(expect.same(ModelVerdict(Set.empty, Some(KnownDifference.MerkleArguments)), verdict(error)))
        )((a, other) => a.and(expect.same(ModelVerdict(Set(Diff("lean", Field.Outcome)), None), verdict(other))))
    })
  }

  test("a runner cut off by the deadline hides nothing the others answered, and a run that compares nothing with a runner fails") { res =>
    Resource
      .make(IO.blocking(Files.createTempDirectory("difffuzz-late"))) { out =>
        IO.blocking {
          Files.deleteIfExists(out.resolve("findings.jsonl"))
          Files.deleteIfExists(out.resolve("late.jsonl"))
          Files.delete(out)
        }
      }
      .use { out =>
        val c = FuzzCase("late", FuzzCase.Source.Surface("1"), "null")
        val right = res.reference(c)
        val wrong = right.copy(gasUsed = right.gasUsed + 1)
        val crash = Fault.Transport(Child.Error.NoRecord(Child.Termination.Exited(1), None, Child.Writing.Whole))
        val cut = ModelReply.Faulted(Fault.Transport(Child.Error.Deadline))
        def replies(rust: Either[Fault, Record], ts: Either[Fault, Record], model: ModelReply) =
          Replies(Right(right), Vector(Peer.Rust -> rust, Peer.Ts -> ts), Some(model))
        val options = Options(out = out, shrinkBudget = 10, lean = Some("lean"))
        val runners = new DiffFuzz.Runners(res.jlvm, res.trace, Vector.empty)
        def judged(r: Replies): IO[Stats] =
          DiffFuzz.judge(options, runners, Child.Never, Vector(Generated(c, CaseSource.Grammar, false)), Vector(r), Stats())
        // the shrinker has no runners here, so what it would replay has another signature and the case is kept
        for {
          gas     <- judged(replies(Right(wrong), Left(Fault.Transport(Child.Error.Deadline)), cut))
          crashed <- judged(replies(Left(Fault.Transport(Child.Error.Deadline)), Left(crash), cut))
          model   <- judged(replies(Left(Fault.Transport(Child.Error.Deadline)), Right(right), ModelReply.Answered(wrong)))
          clean   <- judged(replies(Right(right), Left(Fault.Transport(Child.Error.Deadline)), cut))
          whole   <- judged(replies(Right(right), Right(right), ModelReply.Answered(right)))
          over    <- judged(replies(Right(right), Right(right), ModelReply.OverCap(CapRecord(c.name, right.program, 1L << 24))))
          alone   <- judged(Replies(Left(crash), Vector(Peer.Rust -> Right(right)), Some(ModelReply.Answered(right))))
          saved   <- IO.blocking(new String(Files.readAllBytes(Options.findings(options)), UTF_8))
          shown   <- saved.linesIterator.toVector.traverse(io.circe.parser.parse(_)).liftTo[IO]
          late    <- IO.blocking(new String(Files.readAllBytes(Options.late(options)), UTF_8))
        } yield {
          def of(s: Stats) = (s.findings.map(_.signature), s.cases, s.late, s.model.map(m => (m.compared, m.late, m.faults)))
          expect
            .same((Vector(Set(Diff("rust", Field.Gas))), 0L, 1L, Some((0L, 1L, 0L))), of(gas))
            .and(expect.same((Vector(Set(Diff("ts", Field.Fault))), 0L, 1L, Some((0L, 1L, 0L))), of(crashed)))
            .and(expect.same((Vector(Set(Diff("lean", Field.Gas))), 0L, 1L, Some((1L, 0L, 0L))), of(model)))
            .and(expect.same((Vector.empty[Set[Diff]], 0L, 1L, Some((0L, 1L, 0L))), of(clean)))
            .and(expect.same((Vector.empty[Set[Diff]], 1L, 0L, Some((1L, 0L, 0L))), of(whole)))
            // a model that says a case under the default limit costs over it is wrong; no whole record was compared
            .and(expect.same((Vector(Set(Diff("lean", Field.Outcome), Diff("lean", Field.Gas))), 1L, 0L, Some((0L, 0L, 0L))), of(over)))
            // the reference gave no record: neither the model's nor Rust's was compared with one
            .and(expect.same((Vector(Set(Diff("scala", Field.Fault))), 1L, 0L, Some((0L, 0L, 0L))), of(alone)))
            .and(expect.same((Some(1L), Map.empty[Peer, Long]), (alone.model.map(_.unpaired), alone.compared)))
            // nothing the shrinker ran had the signature, so what is saved is what had it: the replies first given
            .and(expect.same(Vector(Left(crash)), crashed.findings.flatMap(_.replies.others.collect { case (Peer.Ts, r) => r })))
            .and(expect.same(Vector("found", "shrunk"), shown.flatMap(_.hcursor.get[String]("stage").toOption).distinct))
            .and(
              expect.same(
                shown.filter(_.hcursor.get[String]("stage").contains("found")).map(_.hcursor.downField("records").focus),
                shown.filter(_.hcursor.get[String]("stage").contains("shrunk")).map(_.hcursor.downField("records").focus)
              )
            )
            // each case a runner had not answered is kept to run again: the first four
            .and(expect.same(Vector.fill(4)(FuzzCase.row(c).noSpaces), late.linesIterator.toVector))
            .and(
              expect.same(
                Vector(RunFailure.ComparedNothing(Peer.Ts), RunFailure.ModelComparedNothing),
                DiffFuzz.comparedNothing(options, clean)
              )
            )
            .and(
              expect.same(
                Vector(
                  RunFailure.NoCase,
                  RunFailure.ComparedNothing(Peer.Rust),
                  RunFailure.ComparedNothing(Peer.Ts),
                  RunFailure.ModelComparedNothing
                ),
                DiffFuzz.comparedNothing(options, Stats())
              )
            )
            .and(expect.same(Vector.empty[RunFailure], DiffFuzz.comparedNothing(options, whole)))
            .and(expect.same(Vector.empty[RunFailure], DiffFuzz.comparedNothing(options.copy(lean = None), whole)))
        }
      }
  }

  pureTest("a record's fields are exactly what they are: no null, no field, type or spelling a reader would let through") {
    import PathSegment.{Index, Key}
    def key(k:         String): PathSegment = Key(Preview.of(k))
    def refused(error: String, rest: String = "") = s"""{"name":"x","outcome":{"error":$error},"gasUsed":1$rest}"""
    val limit = """{"kind":"OutOfGas","available":5}"""
    val arity = """{"kind":"Arity","op":"!","actual":2,"expected":{"kind":"Exactly","count":1}}"""
    val right = Record("x", None, Record.Outcome.Error(views.JlvmError.OutOfGas(5L)), 1L)
    def nullAt(line:    String, at: PathSegment*) = expect.same(Left(WireError.Null(at.toVector)), Record.fromLine(line))
    def rewritten(line: String) = expect.same(Left(WireError.NotAsWritten(Record.json(right))), Record.fromLine(line))
    def failed(line: String)(is: PartialFunction[WireError, Unit]) =
      expect(Record.fromLine(line).left.exists(is.isDefinedAt), s"$line: ${Record.fromLine(line)}")
    expect
      .same(Right(right), Record.fromLine(refused(limit)))
      // a field that is null is no absent field, at the top or anywhere in an error
      .and(nullAt(refused(limit, ""","program":null"""), key("program")))
      .and(nullAt(refused("""{"kind":"OutOfGas","available":5,"unexpected":null}"""), key("outcome"), key("error"), key("unexpected")))
      .and(
        nullAt(
          refused("""{"kind":"Arity","op":"!","actual":2,"expected":{"kind":"Exactly","count":1,"max":null}}"""),
          key("outcome"),
          key("error"),
          key("expected"),
          key("max")
        )
      )
      .and(nullAt(refused("""{"kind":"OutOfGas","available":5,"x":[1,null]}"""), key("outcome"), key("error"), key("x"), Index(1L)))
      // an unknown field and a missing one, in an error and in what it holds
      .and(failed(refused("""{"kind":"OutOfGas","available":5,"unexpected":1}""")) { case _: WireError.Decode => () })
      .and(failed(refused(arity.replace(""""count":1""", """"count":1,"max":2"""))) { case _: WireError.Decode => () })
      .and(failed(refused("""{"kind":"OutOfGas"}""")) { case _: WireError.Decode => () })
      .and(failed(refused(arity.replace(""","count":1""", ""))) { case _: WireError.Decode => () })
      // text where a number is due, and another spelling of the number
      .and(rewritten("""{"name":"x","outcome":{"error":{"kind":"OutOfGas","available":5}},"gasUsed":"1"}"""))
      .and(rewritten("""{"name":"x","outcome":{"error":{"kind":"OutOfGas","available":5}},"gasUsed":1.0}"""))
      // a field given twice
      .and(failed(refused(limit, ""","gasUsed":1""")) { case _: WireError.Json => () })
  }

  pureTest("a name bound twice, in env, in built or across them, is refused before any runner reads the case") {
    val two = Json.obj("leaf" -> Json.fromString("02"))
    val across = FuzzCase("x", FuzzCase.Source.Surface("""{"var":"$x"}"""), "null", env = Vector("x" -> "1"), built = Vector("x" -> two))
    val cases = List(
      across,
      across.copy(env = Vector("x" -> "1", "x" -> "1"), built = Vector.empty),
      across.copy(env = Vector.empty, built = Vector("x" -> two, "x" -> two))
    )
    val twice = WireError.DuplicateBinding(Preview.of("x"))
    cases
      .foldLeft(success)((acc, c) => acc.and(expect.same(Left(twice), FuzzCase.fromTransport(FuzzCase.transport(c)))))
      .and(expect.same(Left(twice), FuzzCase.fromRow(FuzzCase.row(across).hcursor)))
      .and(expect.same(Right(across.copy(built = Vector("y" -> two))), FuzzCase.distinct(across.copy(built = Vector("y" -> two)))))
  }

  test("the reference runs no case that binds a name twice") { res =>
    val c = FuzzCase(
      "x",
      FuzzCase.Source.Surface("1"),
      "null",
      env = Vector("x" -> "1"),
      built = Vector("x" -> Json.obj("leaf" -> Json.fromString("02")))
    )
    IO(expect.same(Left(Evaluate.Error.Case(WireError.DuplicateBinding(Preview.of("x")))), Evaluate.record(res.jlvm, c)))
  }

  test("a malformed built binding remains a runner fault with its exact cause") { res =>
    IO {
      val c = FuzzCase(
        "invalid recipe",
        FuzzCase.Source.Surface("1"),
        "null",
        built = Vector("a" -> Json.obj("leaf" -> Json.fromString("zz")))
      )
      expect.same(
        Left(
          Evaluate.Error.Binding(
            "a",
            BuiltValues.ReadError.Decode(
              DecodeFailure(List(PathSegment.Key(Preview.of("leaf"))), DecodeReason.PatternMismatch(TextPattern.Hex, Preview.of("zz")))
            )
          )
        ),
        Evaluate.record(res.jlvm, c)
      )
    }
  }

  pureTest("a reference fault during the unlimited metering check is preserved") {
    val fault = Fault.MissingReply
    val c = FuzzCase("metered", FuzzCase.Source.Surface("1"), "null", gasLimit = Some(1L))
    val r = Record(c.name, Some("01"), Record.Outcome.Value(ByteVector(1)), 1L)
    expect.same(Left(fault), Evaluate.metered(_ => Left(fault), c, r))
  }

  test("a fault during gas-case generation survives a later successful reply") { res =>
    IO {
      val fault = Fault.MissingReply
      val gen = new Generator(res.corpus, _ => Left(fault), Some(CaseSource.Grammar))
      val generated = (0L until 30L).iterator.map(gen(seed, _)).find(_.referenceFault.nonEmpty)
      val result = generated.map { g =>
        val successful = Right(Record(g.c.name, None, Record.Outcome.Value(ByteVector(1)), 0L))
        g.replies(Replies(successful, Vector(Peer.Rust -> successful))).scala
      }
      expect.same(Some(Left(fault)), result)
    }
  }

  test("a generation-time fault is saved without a contradictory successful shrink replay") { res =>
    Resource
      .make(IO.blocking(Files.createTempDirectory("difffuzz-reference-fault"))) { out =>
        IO.blocking {
          Files.deleteIfExists(out.resolve("findings.jsonl"))
          Files.delete(out)
        }
      }
      .use { out =>
        val fault = Fault.MissingReply
        val c = FuzzCase("generation fault", FuzzCase.Source.Surface("1"), "null")
        val g = Generated(c, CaseSource.Grammar, false, Some(fault))
        val successful = Right(Record(c.name, None, Record.Outcome.Value(ByteVector(1)), 0L))
        val replies = g.replies(Replies(successful, Vector(Peer.Rust -> successful)))
        val options = Options(out = out, shrinkBudget = 1)
        for {
          stats <- DiffFuzz.judge(
            options,
            new DiffFuzz.Runners(res.jlvm, res.trace, Vector.empty),
            Child.Never,
            Vector(g),
            Vector(replies),
            Stats()
          )
          saved <- IO.blocking(new String(Files.readAllBytes(Options.findings(options)), UTF_8))
          rows  <- saved.linesIterator.toList.traverse(io.circe.parser.parse(_)).liftTo[IO]
        } yield
          expect
            .same(Vector(Finding(Set(Diff("scala", Field.Fault)), c, c, replies, CaseSource.Grammar)), stats.findings)
            .and(expect.same(List(Right("found")), rows.map(_.hcursor.get[String]("stage"))))
      }
  }

  test("the reference's record of every jlvm_v7.json case is the case's row: its outcome and gas") { res =>
    val cases = res.corpus.all
    cases.traverse(c => IO.defer(res.attempt(c).leftMap(Fault.Failure(_)).liftTo[IO]).tupleLeft(c)).map { records =>
      val coverage = expect
        .same(3630, cases.size)
        .and(expect.same(3630, res.rows.size))
        .and(expect.same(res.rows.keySet, cases.map(_.name).toSet))
      records.foldLeft(coverage) {
        case (acc, (c, record)) =>
          val row = res.rows.get(c.name)
          acc
            .and(expect(Some(Record.outcomeJson(record.outcome)) == row.map(_._1), s"${c.name}: outcome"))
            .and(expect(Some(BigInt(record.gasUsed)) == row.map(_._2), s"${c.name}: gas"))
      }
    }
  }

  test("--source selects exactly the generator's sources: replay is refused while the options are read") { res =>
    IO {
      expect
        .same(res.generator.names.toSet, CaseSource.generated.toSet)
        .and(
          expect.same(
            Left(Options.Error.UnknownSource("replay", CaseSource.generated.map(_.wire))),
            Options.parse(List("--source", "replay"))
          )
        )
        .and(expect.same(Right(Some(CaseSource.Text)), Options.parse(List("--source", "text")).map(_.source)))
    }
  }

  test("a seed generates the same cases every time, and each case alone") { res =>
    IO {
      val (a, b) = (res.generator, res.generator)
      val first = (0L until 300L).map(a(seed, _))
      val again = (0L until 300L).map(b(seed, _))
      val alone = List(0L, 17L, 299L).map(i => b(seed, i))
      expect(first == again, "two generators agree")
        .and(expect.same(List(first(0), first(17), first(299)), alone))
        .and(expect(first.map(_.c).distinct.size > 250, s"the cases differ: ${first.map(_.c).distinct.size} distinct"))
    }
  }

  test("every generated case crosses the transport unchanged, as well-formed UTF-8") { res =>
    IO {
      val gen = res.generator
      (0L until 600L).map(gen(seed + 1, _).c).foldLeft(success) { (acc, c) =>
        val texts = (c.source match {
          case FuzzCase.Source.Surface(t) => List(t)
          case FuzzCase.Source.Form(_)    => Nil
        }) ++ List(c.data) ++ c.env.flatMap { case (k, v) => List(k, v) }
        val wellFormed = texts.forall(t => new String(t.getBytes(UTF_8), UTF_8) == t)
        acc
          .and(expect.same(Right(c), FuzzCase.fromTransport(FuzzCase.transport(c))))
          .and(expect(wellFormed, s"${c.name}: a lone surrogate in the text"))
      }
    }
  }

  test("a record reads back as itself, and a record with a key more or less is refused") { res =>
    IO {
      val gen = res.generator
      val records = (0L until 300L).map(i => res.reference(gen(seed + 2, i).c))
      val withExtra = (r: Record) => Record.json(r).mapObject(_.add("json", Json.fromString("1"))).noSpaces
      val withoutGas = (r: Record) => Record.json(r).mapObject(_.remove("gasUsed")).noSpaces
      val extraInOutcome = """{"name":"x","outcome":{"cbor":"01","json":"1"},"gasUsed":1}"""
      val required = Set("name", "outcome", "gasUsed")
      val optional = Set("program")
      def keys(r: Record): Set[String] = Record.json(r).asObject.toList.flatMap(_.keys).toSet
      records
        .foldLeft(success) { (acc, r) =>
          acc
            .and(expect.same(Right(r), Record.fromLine(Record.json(r).noSpaces)))
            .and(expect.same(Left(WireError.Keys(required, optional, keys(r) + "json")), Record.fromLine(withExtra(r))))
            .and(expect.same(Left(WireError.Keys(required, optional, keys(r) - "gasUsed")), Record.fromLine(withoutGas(r))))
        }
        .and(expect.same(Left(WireError.Keys(Set("cbor"), Set.empty, Set("cbor", "json"))), Record.fromLine(extraInOutcome)))
    }
  }

  pureTest("a replay never writes its findings over the file it replays, wherever that file is") {
    val outs = List("target/difffuzz", ".", "target/difffuzz/x")
    val inputs = List(
      "target/difffuzz/findings.jsonl",
      "findings.jsonl",
      "target/difffuzz/replayed-findings.jsonl",
      "./target/difffuzz/findings.jsonl"
    )
    val pairs = for {
      out <- outs
      in  <- inputs
    } yield (out, in)
    pairs.foldLeft(success) {
      case (acc, (out, in)) =>
        Options
          .parse(List("--replay", in, "--out", out))
          .fold(
            e => Left(e).fixtureAt(s"--replay $in --out $out"),
            o => {
              val written = Options.findings(o).toAbsolutePath.normalize
              acc.and(expect(written != java.nio.file.Paths.get(in).toAbsolutePath.normalize, s"--replay $in --out $out writes $written"))
            }
          )
    }
  }

  /** A shell script run as a runner: what it replies to `lines`, and what is wrong at its end. */
  private def scripted(
    script:   String,
    lines:    Vector[String],
    deadline: FiniteDuration = 60.seconds,
    stall:    FiniteDuration = 60.seconds
  ): IO[(Vector[Either[Child.Error, String]], Vector[Child.Error])] =
    Resource
      .make(IO.blocking(Files.createTempFile("difffuzz-script", ".stderr")))(f => IO.blocking(Files.deleteIfExists(f)).void)
      .flatMap(log => Child("script", List("sh", "-c", script), java.nio.file.Paths.get("").toAbsolutePath, log.toFile))
      .use(child => IO.monotonic.flatMap(now => child.run(lines, stall, now + deadline)).product(child.finish))

  test("a record is a line: one its newline never followed is a fault of its case, though it reads as one") { _ =>
    import Child.Error.Unterminated
    import Child.Termination.Exited
    for {
      cut  <- scripted("read a; echo one; read b; printf two; exit 3", Vector("a", "b"))
      only <- scripted("read a; printf two", Vector("a"))
    } yield
      expect
        .same((Vector(Right("one"), Left(Unterminated(Exited(3), Preview.of("two"), Child.Writing.Whole))), Vector.empty), cut)
        .and(expect.same((Vector(Left(Unterminated(Exited(0), Preview.of("two"), Child.Writing.Whole))), Vector.empty), only))
  }

  test("a runner that fails with no case left to blame fails the run, and one the driver killed does not") { _ =>
    import Child.Error.{Shutdown, Surplus}
    import Child.Termination.Exited
    for {
      clean   <- scripted("while read a; do echo one; done", Vector("a", "b"))
      failed  <- scripted("read a; echo one; read b; exit 3", Vector("a"))
      surplus <- scripted("read a; echo one; read b; echo two", Vector("a"))
      killed  <- scripted("read a; echo one; sleep 600; :", Vector("a", "b"), deadline = 2.seconds)
      never   <- scripted("exit 3", Vector.empty)
    } yield
      expect
        .same((Vector(Right("one"), Right("one")), Vector.empty), clean)
        .and(expect.same((Vector(Right("one")), Vector(Shutdown(Exited(3)))), failed))
        .and(expect.same((Vector(Right("one")), Vector(Surplus(Preview.of("two")))), surplus))
        .and(
          expect.same((Vector(Right("one"), Left(Trouble.CutOff(Wrote.Whole))), Vector.empty), killed.leftMap(_.map(_.leftMap(trouble))))
        )
        .and(expect.same((Vector.empty, Vector.empty), never))
  }

  test("a runner that hangs on every line is cut off at the deadline: each line is late, none is blamed, none waits") { _ =>
    val log = Files.createTempFile("difffuzz-hang", ".stderr")
    // `; :` keeps the shell alive with sleep as its child, in every shell: killing the shell alone would not end the read
    Child("hang", List("sh", "-c", "sleep 600; :"), java.nio.file.Paths.get("").toAbsolutePath, log.toFile).use { child =>
      IO.monotonic.flatMap { start =>
        child
          .run(Vector("a", "b", "c"), stall = 60.seconds, deadline = start + 2.seconds)
          .flatMap(replies => IO.monotonic.map(end => (replies, end - start)))
      }
    }
      .guarantee(IO.blocking(Files.deleteIfExists(log)).void)
      .map {
        case (replies, took) =>
          expect
            .same(
              Vector(Left(Trouble.CutOff(Wrote.Whole)), Left(Trouble.Deadline), Left(Trouble.Deadline)),
              replies.map(_.leftMap(trouble))
            )
            .and(expect(took < 30.seconds, s"took $took: a stall of 60 s per line would have taken 180 s"))
      }
  }

  test("a runner that answers without reading its input fails the run, whether the driver kills it or it refuses the rest") { _ =>
    import Child.Error.InputRefused
    import Child.Termination.{Hung, Killed}
    // three lines of 200 KB: past any pipe's capacity, so the writer blocks while the replies are already read
    val lines = Vector.fill(3)("x" * 200000)
    val answers = Vector("a", "b", "c").map(Right(_))
    def terminations(errors: Vector[Child.Error]) = errors.map { case InputRefused(t, _: java.io.IOException) => Some(t); case _ => None }
    for {
      late    <- scripted("echo a; echo b; echo c; sleep 600; :", lines, deadline = 2.seconds).timed
      stalled <- scripted("echo a; echo b; echo c; sleep 600; :", lines, stall = 1.second).timed
      closed  <- scripted("exec 0<&-; echo a; echo b; echo c; sleep 600; :", lines).timed
    } yield
      List(late -> Killed(Child.Kill.Deadline), stalled -> Killed(Child.Kill.Stalled), closed -> Hung).foldLeft(success) {
        case (acc, ((took, (replies, errors)), termination)) =>
          acc
            .and(expect.same(answers, replies))
            .and(expect.same(Vector(Some(termination)), terminations(errors)))
            .and(expect(took < 30.seconds, s"took $took: the blocked writer outlived the kill"))
      }
  }

  pureTest("a batch's end is judged the same way for every reading, writing and kill") {
    import Child.Error.{CutOff, InputRefused, NoRecord, Unterminated}
    import Child.Verdict.{Answered, OfCase, OfRun}
    import Child.{Kill, Reading, Termination, Verdict, Writing}
    val (read, wrote) = (new java.io.IOException("read"), new java.io.IOException("write"))
    val malformed = new java.nio.charset.MalformedInputException(1)
    val writings = List(Writing.Whole, Writing.Refused(wrote), Writing.Cut(wrote))
    val kills = List(None, Some(Kill.Stalled), Some(Kill.Deadline))
    val t = Termination.Hung
    def none(cause: Option[Throwable]) = writings.map(w => OfCase(NoRecord(t, cause, w)))
    val partial = writings.map(w => OfCase(Unterminated(t, Preview.of("two"), w)))
    // by the deadline, only the refused write is the runner's fault
    def late(cause: Option[Throwable]) = writings.map {
      case w @ (Writing.Whole | Writing.Cut(_)) => OfCase(CutOff(cause, w))
      case w @ Writing.Refused(_)               => OfCase(NoRecord(t, cause, w))
    }
    val unread = OfRun(InputRefused(t, wrote))
    // for each reading, a row for each kill (none, stalled, deadline): written whole, refused, cut by the driver's stop
    val table: List[(Reading, List[List[Verdict]])] = List(
      Reading.Whole                                           -> List.fill(3)(List(Answered, unread, unread)),
      Reading.Malformed(malformed)                            -> List.fill(3)(none(Some(malformed))),
      Reading.Ended                                           -> List(none(None), none(None), late(None)),
      Reading.Unterminated(ByteVector("two".getBytes(UTF_8))) -> List(partial, partial, late(None)),
      Reading.Failed(read)                                    -> List(none(Some(read)), none(Some(read)), late(Some(read)))
    )
    def seen(reading: Reading, writing: Writing): List[Throwable] = {
      val ofRead = reading match {
        case Reading.Malformed(cause)                                => List(cause)
        case Reading.Failed(cause)                                   => List(cause)
        case Reading.Whole | Reading.Ended | Reading.Unterminated(_) => Nil
      }
      ofRead ++ failure(writing)
    }
    def failure(writing: Writing): List[Throwable] = writing match {
      case Writing.Whole          => Nil
      case Writing.Refused(cause) => List(cause)
      case Writing.Cut(cause)     => List(cause)
    }
    def kept(verdict: Verdict): List[Throwable] = verdict match {
      case Answered      => Nil
      case OfRun(error)  => causes(error)
      case OfCase(error) => causes(error)
    }
    def causes(error: Child.Error): List[Throwable] = error match {
      case NoRecord(_, cause, w)                                                   => cause.toList ++ failure(w)
      case CutOff(cause, w)                                                        => cause.toList ++ failure(w)
      case Unterminated(_, _, w)                                                   => failure(w)
      case InputRefused(_, cause)                                                  => List(cause)
      case Child.Error.Deadline | Child.Error.Shutdown(_) | Child.Error.Surplus(_) => Nil
    }
    val judged = for {
      (reading, rows) <- table
      (kill, row)     <- kills.zip(rows)
      (writing, want) <- writings.zip(row)
    } yield (reading, writing, kill) -> (want, Child.verdict(reading, writing, kill, t))
    judged.foldLeft(expect.same(45, judged.size)) {
      case (acc, (at, (want, got))) =>
        val (saw, has) = (seen(at._1, at._2), kept(got))
        acc
          .and(expect(want == got, s"$at: $got, want $want"))
          .and(expect(saw.size == has.size && saw.zip(has).forall(_ eq _), s"$at: saw $saw, kept $has"))
    }
  }

  /** How a batch was written, without the cause of a failure. */
  private enum Wrote {
    case Whole, Refused, Cut
  }

  private def wrote(w: Child.Writing): Wrote = w match {
    case Child.Writing.Whole      => Wrote.Whole
    case Child.Writing.Refused(_) => Wrote.Refused
    case Child.Writing.Cut(_)     => Wrote.Cut
  }

  /**
   * What a scripted runner left of a case: which error, how the runner was, and how it was written. A kill ends the read
   * with the end of the output or with an I/O error, as it falls, so only a line that is no text is told apart.
   */
  private enum Trouble {
    case Deadline
    case CutOff(wrote: Wrote)
    case NoRecord(termination: Child.Termination, malformed: Boolean, wrote: Wrote)
    case Unterminated(termination: Child.Termination, output: Preview, wrote: Wrote)
    case Other(error: Child.Error)
  }

  private def trouble(e: Child.Error): Trouble = e match {
    case Child.Error.Deadline                                                           => Trouble.Deadline
    case Child.Error.CutOff(None | Some(_: java.io.IOException), w)                     => Trouble.CutOff(wrote(w))
    case Child.Error.NoRecord(t, Some(_: java.nio.charset.CharacterCodingException), w) => Trouble.NoRecord(t, true, wrote(w))
    case Child.Error.NoRecord(t, None | Some(_: java.io.IOException), w)                => Trouble.NoRecord(t, false, wrote(w))
    case Child.Error.Unterminated(t, out, w)                                            => Trouble.Unterminated(t, out, wrote(w))
    case other                                                                          => Trouble.Other(other)
  }

  test("a runner that stops answering, by how its output ends, whether it takes its input, and what stops it") { _ =>
    import Child.Kill.{Deadline, Stalled}
    import Child.Termination.{Exited, Hung, Killed}
    // the first case is small and answered; the second is past any pipe's capacity, so a runner that leaves it unread blocks
    // its writer, and one that closes its input refuses it
    val lines = Vector("a", "x" * 400000)
    val takes = "read a; echo one; read b; "
    val refuses = "read a; echo one; exec 0<&-; sleep 0.3; "
    val ignores = "read a; echo one; "
    val (hang, close, two, bad) = ("sleep 600; :", "exec 1>&-; ", "printf two; ", "printf '\\377\\n'; ")
    val two2 = Preview.of("two")
    final case class Row(script: String, kill: Option[Child.Kill], left: Trouble*)
    val rows = List(
      // the output ends, with no kill
      Row(takes + "exit 3", None, Trouble.NoRecord(Exited(3), false, Wrote.Whole)),
      Row(refuses + "exit 3", None, Trouble.NoRecord(Exited(3), false, Wrote.Refused)),
      Row(ignores + close + hang, None, Trouble.NoRecord(Hung, false, Wrote.Cut)),
      Row(takes + two + "exit 3", None, Trouble.Unterminated(Exited(3), two2, Wrote.Whole)),
      Row(refuses + two + "exit 3", None, Trouble.Unterminated(Exited(3), two2, Wrote.Refused)),
      Row(ignores + two + close + hang, None, Trouble.Unterminated(Hung, two2, Wrote.Cut)),
      // a line that is no text
      Row(takes + bad + hang, None, Trouble.NoRecord(Hung, true, Wrote.Whole)),
      Row(refuses + bad + hang, None, Trouble.NoRecord(Hung, true, Wrote.Refused)),
      Row(ignores + bad + hang, None, Trouble.NoRecord(Hung, true, Wrote.Cut)),
      // the output held open until the case has taken too long
      Row(takes + hang, Some(Stalled), Trouble.NoRecord(Killed(Stalled), false, Wrote.Whole)),
      Row(refuses + hang, Some(Stalled), Trouble.NoRecord(Killed(Stalled), false, Wrote.Refused)),
      Row(ignores + hang, Some(Stalled), Trouble.NoRecord(Killed(Stalled), false, Wrote.Cut)),
      // and until the deadline: only the refused write is known to be the runner's
      Row(takes + hang, Some(Deadline), Trouble.CutOff(Wrote.Whole)),
      Row(refuses + hang, Some(Deadline), Trouble.NoRecord(Killed(Deadline), false, Wrote.Refused)),
      Row(ignores + hang, Some(Deadline), Trouble.CutOff(Wrote.Cut)),
      // the same with a line begun: the kill may end the read with the bytes or without them
      Row(
        takes + two + hang,
        Some(Stalled),
        Trouble.Unterminated(Killed(Stalled), two2, Wrote.Whole),
        Trouble.NoRecord(Killed(Stalled), false, Wrote.Whole)
      ),
      Row(
        refuses + two + hang,
        Some(Stalled),
        Trouble.Unterminated(Killed(Stalled), two2, Wrote.Refused),
        Trouble.NoRecord(Killed(Stalled), false, Wrote.Refused)
      ),
      Row(
        ignores + two + hang,
        Some(Stalled),
        Trouble.Unterminated(Killed(Stalled), two2, Wrote.Cut),
        Trouble.NoRecord(Killed(Stalled), false, Wrote.Cut)
      ),
      Row(takes + two + hang, Some(Deadline), Trouble.CutOff(Wrote.Whole)),
      Row(refuses + two + hang, Some(Deadline), Trouble.NoRecord(Killed(Deadline), false, Wrote.Refused)),
      Row(ignores + two + hang, Some(Deadline), Trouble.CutOff(Wrote.Cut))
    )
    rows.parTraverse { row =>
      val limits = row.kill match {
        case None           => (60.seconds, 60.seconds)
        case Some(Stalled)  => (60.seconds, 2.seconds)
        case Some(Deadline) => (2.seconds, 60.seconds)
      }
      scripted(row.script, lines, deadline = limits._1, stall = limits._2).tupleLeft(row)
    }
      .map(_.foldLeft(expect.same(21, rows.size)) {
        case (acc, (row, (replies, errors))) =>
          val got = replies.map(_.leftMap(trouble))
          acc
            .and(expect(row.left.exists(l => got == Vector(Right("one"), Left(l))), s"${row.script} (${row.kill}): $got"))
            .and(expect(errors.isEmpty, s"${row.script} (${row.kill}): $errors"))
      })
  }

  test("what a runner did wrong before the deadline is its fault, though the deadline passes while it is asked how it ended") { _ =>
    val lines = Vector.fill(2)("x" * 200000)
    // goes wrong at once, and is found so for longer than the deadline, which cuts off only the line after
    for {
      ended <- scripted("exec 1>&-; sleep 600; :", lines, deadline = 1.second).map(_._1)
    } yield
      expect.same(
        Vector(Left(Trouble.NoRecord(Child.Termination.Hung, false, Wrote.Cut)), Left(Trouble.Deadline)),
        ended.map(_.leftMap(trouble))
      )
  }

  test("every operation is the root of a generated case, and the reader refuses exactly these cases, by source and kind") { res =>
    IO {
      val gen = res.generator
      val read = (0L until 4000L).map { i =>
        val g = gen(seed + 3, i)
        g.source -> (g.c.source match {
          case FuzzCase.Source.Surface(t) => xyz.kd5ujc.jlvm.Parser.parse(t).map(_.expr)
          case FuzzCase.Source.Form(b)    => xyz.kd5ujc.jlvm.Parser.decode(b).map(_.expr)
        })
      }
      val roots = read
        .flatMap(_._2.toOption)
        .collect {
          case xyz.kd5ujc.jlvm.Expr.Apply(op, _)  => op
          case xyz.kd5ujc.jlvm.Expr.Spread(op, _) => op
        }
        .toSet
      // every refusal, counted by the source that made it and its kind: none is dropped unseen
      val refused = read.collect { case (source, Left(e)) => (source, e.kind) }.groupMapReduce(identity)(_ => 1)(_ + _)
      val expected = Map(
        (CaseSource.Grammar, JlvmErrorKind.Malformed)      -> 57,
        (CaseSource.Grammar, JlvmErrorKind.Limit)          -> 1,
        (CaseSource.Rules, JlvmErrorKind.Malformed)        -> 6,
        (CaseSource.Rules, JlvmErrorKind.Limit)            -> 1,
        (CaseSource.Crypto, JlvmErrorKind.Malformed)       -> 13,
        (CaseSource.FromCorpus, JlvmErrorKind.Malformed)   -> 148,
        (CaseSource.FromCorpus, JlvmErrorKind.Limit)       -> 5,
        (CaseSource.SharedVector, JlvmErrorKind.Malformed) -> 5,
        (CaseSource.Deep, JlvmErrorKind.Limit)             -> 17,
        (CaseSource.Text, JlvmErrorKind.Malformed)         -> 157,
        (CaseSource.Text, JlvmErrorKind.Limit)             -> 1,
        // 35 of them hold a literal with no JSON surface form (jlvm.md section 1), each named below
        (CaseSource.Form, JlvmErrorKind.Malformed) -> 278,
        (CaseSource.Form, JlvmErrorKind.Limit)     -> 32
      )
      // each refusal for a literal with no surface form, by the index of its case and its whole reason: the generator
      // places rationals at the digit and scale bounds and with no terminating decimal, and hex text, in literals,
      // defaults and whole programs, so every JLVM's check meets them
      val overLong: xyz.kd5ujc.jlvm.JlvmError.MalformedReason = xyz.kd5ujc.jlvm.JlvmError.MalformedReason.Render(
        xyz.kd5ujc.core.canonical.CanonicalJson.RenderError
          .Canonical(xyz.kd5ujc.core.canonical.CanonicalError.NotJsonRepresentable(xyz.kd5ujc.core.canonical.NotJson.OverLongNumber))
      )
      val nonTerminating: xyz.kd5ujc.jlvm.JlvmError.MalformedReason = xyz.kd5ujc.jlvm.JlvmError.MalformedReason.Render(
        xyz.kd5ujc.core.canonical.CanonicalJson.RenderError.Canonical(
          xyz.kd5ujc.core.canonical.CanonicalError.NotJsonRepresentable(xyz.kd5ujc.core.canonical.NotJson.NonTerminatingRational)
        )
      )
      val hexText: xyz.kd5ujc.jlvm.JlvmError.MalformedReason = xyz.kd5ujc.jlvm.JlvmError.MalformedReason.HexTextSurface
      val unwritable = read.zipWithIndex.collect {
        case ((_, Left(xyz.kd5ujc.jlvm.JlvmError.Malformed(r: xyz.kd5ujc.jlvm.JlvmError.MalformedReason.Render))), i) => (i, r)
        case ((_, Left(xyz.kd5ujc.jlvm.JlvmError.Malformed(xyz.kd5ujc.jlvm.JlvmError.MalformedReason.HexTextSurface))), i) =>
          (i, xyz.kd5ujc.jlvm.JlvmError.MalformedReason.HexTextSurface)
      }
      expect
        .same(Set.empty[Op], Op.values.toSet -- roots)
        .and(expect.same(expected, refused))
        .and(
          expect.same(
            List(
              277  -> hexText,
              281  -> overLong,
              343  -> overLong,
              693  -> overLong,
              868  -> overLong,
              1132 -> overLong,
              1329 -> overLong,
              1360 -> hexText,
              1363 -> hexText,
              1391 -> overLong,
              1911 -> overLong,
              1962 -> overLong,
              2040 -> overLong,
              2055 -> overLong,
              2204 -> overLong,
              2355 -> overLong,
              2591 -> hexText,
              2614 -> nonTerminating,
              2713 -> overLong,
              2717 -> overLong,
              2736 -> overLong,
              3020 -> overLong,
              3063 -> overLong,
              3230 -> overLong,
              3242 -> nonTerminating,
              3316 -> hexText,
              3397 -> hexText,
              3453 -> overLong,
              3482 -> overLong,
              3517 -> overLong,
              3578 -> overLong,
              3589 -> overLong,
              3683 -> nonTerminating,
              3761 -> overLong,
              3818 -> overLong
            ),
            unwritable.toList
          )
        )
        // the same counts, each named, so a moved count says which source and kind moved
        .and(expected.toList.foldMap { case (key, n) => expect(refused.get(key).contains(n), s"$key: $n, got ${refused.get(key)}") })
    }
  }

  test("the rules source meets the naming rules' refusals, and those of get") { res =>
    IO {
      val gen = new Generator(res.corpus, res.attempt, Some(CaseSource.Rules))
      val outcomes = (0L until 2000L).map(gen(seed, _)).toVector.map(g => res.reference(g.c.copy(gasLimit = None)).outcome)
      def refused(reason: PartialFunction[views.JlvmError, Unit]): Int =
        outcomes.count { case Record.Outcome.Error(e) => reason.isDefinedAt(e); case _: Record.Outcome.Value => false }
      expect
        .same(107, refused { case views.JlvmError.Malformed(_: views.JlvmMalformedReason.BindingShadow) => () })
        .and(expect.same(18, refused { case views.JlvmError.Malformed(_: views.JlvmMalformedReason.UnboundBinding) => () }))
        .and(expect.same(185, refused { case views.JlvmError.Domain(_, _: views.JlvmDomainReason.ComputedPath) => () }))
        .and(expect.same(18, refused { case views.JlvmError.Type(Op.Get, _) => () }))
    }
  }

  test("the reference keeps its metering rules at the limits the generator places: the exact cost, one below, inside") { res =>
    IO {
      val gen = res.generator
      val limited = (0L until 3000L).map(gen(seed + 4, _)).filter(_.c.gasLimit.isDefined)
      limited.foldLeft(expect(limited.count(_.boundary) > 200, s"${limited.count(_.boundary)} cases at their exact cost or one below")) {
        (acc, g) =>
          acc.and(
            expect(
              Evaluate.metered(res.attempt, g.c, res.reference(g.c)) == Right(true),
              s"${g.c.name}: ${FuzzCase.row(g.c).noSpaces.take(300)}"
            )
          )
      }
    }
  }
}
