package xyz.kd5ujc.crypto.zk

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path, Paths}

import cats.effect.{ExitCode, IO, IOApp}

import xyz.kd5ujc.crypto.{FixtureInvariant, FixtureViolation}
import xyz.kd5ujc.models.crypto_errors.Groth16ErrorKind
import xyz.kd5ujc.models.zk_vectors.ZkGroth16Result

import io.circe.syntax._
import io.circe.{Json, parser}
import scodec.bits.ByteVector
import weaver.SimpleIOSuite

/**
 * Conformance vectors for docs/specs/zk.md sections 1 and 2, from the reference engine: the BN254 operations on
 * exact-width bytes and the SP1 Groth16 verifier, each with the outcome a conforming implementation must give.
 */
object ZkVectors {

  val path: Path = Paths.get("shared", "vectors", "zk_v1.json")

  /** A committed fixture that does not parse or decode fails generation with circe's own failure. */
  private def get[A](e: Either[io.circe.Error, A]): A = e.toTry.get

  private def read(name: String): Json =
    get(parser.parse(new String(Files.readAllBytes(Paths.get("docs", "test-vectors", "zk", name)), UTF_8)))

  /**
   * go-ethereum's precompile vectors as (name, input, expected output), every row of the corpus; the precompiles
   * zero-pad short input, which callers apply. A committed file that is not such a corpus fails with circe's failure or
   * a [[FixtureViolation]] naming the corpus, row and field.
   */
  def geth(corpus: GethCorpus): List[(String, ByteVector, ByteVector)] = {
    val rows = get(read(s"${corpus.file}.json").as[List[Json]]).zipWithIndex.map {
      case (m, row) =>
        def hx(field: GethField) =
          ByteVector
            .fromHex(get(m.hcursor.get[String](field.name)))
            .toRight(FixtureViolation(FixtureInvariant.GethHex(corpus, row, field)))
            .toTry
            .get
        (get(m.hcursor.get[String]("Name")), hx(GethField.Input), hx(GethField.Expected))
    }
    FixtureViolation.ensure(rows.size == corpus.rows, FixtureInvariant.GethRows(corpus, rows.size))
    rows
  }

  /** A go-ethereum row's hex fields. */
  enum GethField(val name: String) {
    case Input extends GethField("Input")
    case Expected extends GethField("Expected")
  }

  /** A pairing precompile's output: one, or zero; any other word is not a result. */
  private def pairingOutput(row: Int, out: ByteVector): Boolean =
    (if (out == word(1)) Some(true) else if (out == word(0)) Some(false) else None)
      .toRight(FixtureViolation(FixtureInvariant.GethPairingOutput(row)))
      .toTry
      .get

  /** go-ethereum's corpora and their row counts: each is replayed whole. */
  enum GethCorpus(val file: String, val rows: Int) {
    case Add extends GethCorpus("bn256Add", 16)
    case Mul extends GethCorpus("bn256ScalarMul", 19)
    case Pairing extends GethCorpus("bn256Pairing", 14)
  }

  private val engine = Bn254Engine.reference

  private def word(x: BigInt): ByteVector = Bn254.be32(x)
  private val g1: ByteVector = word(1) ++ word(2)
  private val offCurve: ByteVector = word(1) ++ word(3)
  private val nonCanonical: ByteVector = word(Bn254.P) ++ word(2)
  private val g2: ByteVector = Bn254.encodeG2(Some(Sp1Groth16.VerifyingKey.gamma))
  private val offTwist: ByteVector = g2.update(127, (g2(127) ^ 1).toByte)

  /** On the twist but outside the order-r subgroup (x = 2 + i), as Sp1Groth16Suite plants it. */
  private val nonSubgroup: ByteVector = Bn254.encodeG2(
    Some(
      Bn254.G2(
        Bn254.Fp2(2, 1),
        Bn254.Fp2(
          BigInt("7292567877523311580221095596750716176434782432868683424513645834767876293070"),
          BigInt("19659275751359636165940301690575149581329631496732780143538578556285923319774")
        )
      )
    )
  )

  /** Each row's whole outcome is checked before its kind or value is written; a mismatch fails generation. */
  private def checked[A](expected: A, actual: A, invariant: (A, A) => FixtureInvariant): A = {
    FixtureViolation.ensure(actual == expected, invariant(expected, actual))
    actual
  }

  private def point(r: Either[ZkError, ByteVector]): Json =
    r.fold(e => Json.obj("error" -> e.kind.wire.asJson), p => Json.obj("point" -> p.toHex.asJson))

  private def add(name: String, a: ByteVector, b: ByteVector, expected: Either[ZkError, ByteVector]): Json =
    Json.obj(
      "name"   -> name.asJson,
      "a"      -> a.toHex.asJson,
      "b"      -> b.toHex.asJson,
      "result" -> point(checked(expected, engine.add(a, b), FixtureInvariant.ZkPoint(_, _)))
    )

  private def mul(name: String, p: ByteVector, k: ByteVector, expected: Either[ZkError, ByteVector]): Json =
    Json.obj(
      "name"   -> name.asJson,
      "point"  -> p.toHex.asJson,
      "scalar" -> k.toHex.asJson,
      "result" -> point(checked(expected, engine.mul(p, k), FixtureInvariant.ZkPoint(_, _)))
    )

  private def pairing(name: String, pairs: Vector[(ByteVector, ByteVector)], expected: Either[ZkError, Boolean]): Json =
    Json.obj(
      "name"  -> name.asJson,
      "pairs" -> pairs.map { case (a, b) => Json.obj("g1" -> a.toHex.asJson, "g2" -> b.toHex.asJson) }.asJson,
      "result" -> checked(expected, engine.pairing(pairs), FixtureInvariant.ZkPairing(_, _))
        .fold(e => Json.obj("error" -> e.kind.wire.asJson), v => Json.obj("value" -> v.asJson))
    )

  private def malformed(r: ZkError.MalformedReason): Either[ZkError, Nothing] = Left(ZkError.Malformed(r))
  private def invalid(r:   ZkError.PointReason): Either[ZkError, Nothing] = Left(ZkError.InvalidPoint(r))

  val adds: List[Json] =
    geth(GethCorpus.Add).map {
      case (n, in, out) => val x = in.take(128).padRight(128); add(s"go-ethereum $n", x.take(64), x.drop(64), Right(out))
    } ++
    List(
      add("a 63-byte point", g1.drop(1), g1, malformed(ZkError.MalformedReason.Width(ZkError.Encoding.G1Point, 64, 63))),
      add("a coordinate equal to p", nonCanonical, g1, malformed(ZkError.MalformedReason.NonCanonical(ZkError.Coordinate.G1X))),
      add("a point off the curve", g1, offCurve, invalid(ZkError.PointReason.NotOnCurve(ZkError.Group.G1))),
      add("the identity and G", ByteVector.low(64), g1, Right(g1))
    )

  val muls: List[Json] =
    geth(GethCorpus.Mul).map {
      case (n, in, out) => val x = in.take(96).padRight(96); mul(s"go-ethereum $n", x.take(64), x.drop(64), Right(out))
    } ++
    List(
      mul("a 31-byte scalar", g1, word(2).drop(1), malformed(ZkError.MalformedReason.Width(ZkError.Encoding.Scalar, 32, 31))),
      mul("a point off the curve", offCurve, word(2), invalid(ZkError.PointReason.NotOnCurve(ZkError.Group.G1))),
      mul("r times G is the identity", g1, word(Bn254.R), Right(ByteVector.low(64))),
      // G has order r, so 2^256 - 1 multiplies it as its residue, 5 r below it
      mul(
        "the largest 256-bit scalar",
        g1,
        ByteVector.high(32),
        Right(Bn254.encodeG1(Bn254.mulG1(Some(Bn254.G1(1, 2)), (BigInt(1) << 256) - 1 - 5 * Bn254.R)))
      )
    )

  val pairings: List[Json] =
    geth(GethCorpus.Pairing).zipWithIndex.map {
      case ((n, in, out), row) =>
        // every row is whole pairs: a row of another width would fail generation here, not be skipped
        FixtureViolation.ensure(in.size % 192 == 0, FixtureInvariant.GethPartialPair(in.size))
        pairing(s"go-ethereum $n", in.grouped(192).map(c => c.take(64) -> c.drop(64)).toVector, Right(pairingOutput(row, out)))
    } ++
    List(
      pairing("no pairs", Vector.empty, Right(true)),
      pairing("e(G, Q) alone", Vector(g1 -> g2), Right(false)),
      pairing("e(G, Q) e(-G, Q)", Vector(g1 -> g2, Bn254.encodeG1(Bn254.negG1(Some(Bn254.G1(1, 2)))) -> g2), Right(true)),
      pairing("a G2 point off the twist", Vector(g1 -> offTwist), invalid(ZkError.PointReason.NotOnCurve(ZkError.Group.G2))),
      pairing("a G2 point outside the subgroup", Vector(g1 -> nonSubgroup), invalid(ZkError.PointReason.NotInSubgroup)),
      pairing("a G1 point off the curve", Vector(offCurve -> g2), invalid(ZkError.PointReason.NotOnCurve(ZkError.Group.G1))),
      pairing("a 127-byte G2 point", Vector(g1 -> g2.drop(1)), malformed(ZkError.MalformedReason.Width(ZkError.Encoding.G2Point, 128, 127)))
    )

  // ---- SP1 Groth16

  /** An SP1 proof: a 32-byte program key, non-empty public values, and the wrapper's proof bytes. */
  final case class Sp1Proof(vkey: ByteVector, publicValues: ByteVector, proofBytes: ByteVector)

  /** metakit's SP1 proofs. */
  enum Sp1Fixture(val file: String) {
    case Premium extends Sp1Fixture("sp1-groth16-premium.json")
    case Shielded extends Sp1Fixture("sp1-groth16-shielded.json")
  }

  /** An SP1 fixture's hex fields. */
  enum Sp1Field(val name: String) {
    case Vkey extends Sp1Field("vkey")
    case PublicValues extends Sp1Field("publicValues")
    case ProofBytes extends Sp1Field("proofBytes")
  }

  /**
   * An SP1 fixture, its fields checked before any is read by position: the program key and proof bytes at their exact
   * widths, the public values non-empty. A file that is not such a fixture fails with circe's failure or a
   * [[FixtureViolation]] naming the fixture and field.
   */
  def sp1Proof(which: Sp1Fixture): Sp1Proof = sp1ProofOf(which, read(which.file))

  /** [[sp1Proof]] of a fixture's JSON. */
  def sp1ProofOf(which: Sp1Fixture, json: Json): Sp1Proof = {
    val c = json.hcursor
    def hx(field: Sp1Field) =
      ByteVector
        .fromHex(get(c.get[String](field.name)).stripPrefix("0x"))
        .toRight(FixtureViolation(FixtureInvariant.Sp1Hex(which, field)))
        .toTry
        .get
    def width(field: Sp1Field, b: ByteVector, expected: Long): ByteVector = {
      FixtureViolation.ensure(b.size == expected, FixtureInvariant.Sp1Width(which, field, expected, b.size))
      b
    }
    val values = hx(Sp1Field.PublicValues)
    FixtureViolation.ensure(values.nonEmpty, FixtureInvariant.Sp1Empty(which, Sp1Field.PublicValues))
    Sp1Proof(
      width(Sp1Field.Vkey, hx(Sp1Field.Vkey), 32L),
      values,
      width(Sp1Field.ProofBytes, hx(Sp1Field.ProofBytes), Sp1Groth16.ProofLength)
    )
  }

  private val premium = sp1Proof(Sp1Fixture.Premium)
  private val shielded = sp1Proof(Sp1Fixture.Shielded)

  private def flip(b:    ByteVector, i: Long): ByteVector = b.update(i, (b(i) ^ 1).toByte)
  private def setWord(b: ByteVector, i: Int, v: BigInt): ByteVector = b.patch(4L + 32L * i, word(v))
  private def wordAt(b:  ByteVector, i: Int): BigInt = BigInt(1, b.slice(4L + 32L * i, 4L + 32L * (i + 1)).toArray)

  private def groth16Result(r: Either[Groth16Error, Unit]): String =
    r.fold[ZkGroth16Result](_.kind, _ => ZkGroth16Result.Verified) match {
      case k: Groth16ErrorKind        => k.wire
      case l: ZkGroth16Result.Literal => l.wire
    }

  private def sp1(
    name:         String,
    vkey:         ByteVector,
    publicValues: ByteVector,
    proofBytes:   ByteVector,
    expected:     Either[Groth16Error, Unit]
  ): Json =
    Json.obj(
      "name"         -> name.asJson,
      "programVKey"  -> vkey.toHex.asJson,
      "publicValues" -> publicValues.toHex.asJson,
      "proofBytes"   -> proofBytes.toHex.asJson,
      "result" -> groth16Result(
        checked(expected, Sp1Groth16.verify(engine)(vkey, publicValues, proofBytes), FixtureInvariant.Groth16(_, _))
      ).asJson
    )

  val sp1Groth16: List[Json] = {
    val f = premium
    val p = f.proofBytes
    // proof words start at word 3 (after exit code, VK root, nonce): A.x, A.y, B (4 words), C.x, C.y
    val nonSub = List(
      5 -> BigInt(1),
      6 -> BigInt(2),
      7 -> BigInt("19659275751359636165940301690575149581329631496732780143538578556285923319774"),
      8 -> BigInt("7292567877523311580221095596750716176434782432868683424513645834767876293070")
    ).foldLeft(p) { case (b, (i, v)) => setWord(b, i, v) }
    import Groth16Error.{Framing, InvalidReason, MalformedReason, Subject}
    val verified = Right(())
    val failed = Left(Groth16Error.PairingCheckFailed)
    def invalid(r:   InvalidReason) = Left(Groth16Error.InvalidProof(r))
    def curve(r:     ZkError.PointReason) = invalid(InvalidReason.Curve(ZkError.InvalidPoint(r)))
    def malformed(r: MalformedReason) = Left(Groth16Error.Malformed(r))
    def rejected(r:  Framing) = Left(Groth16Error.Rejected(r))
    val g1OffCurve = curve(ZkError.PointReason.NotOnCurve(ZkError.Group.G1))
    List(
      sp1("premium: verifies", f.vkey, f.publicValues, p, verified),
      sp1("shielded: verifies", shielded.vkey, shielded.publicValues, shielded.proofBytes, verified),
      sp1("the last proof byte flipped", f.vkey, f.publicValues, flip(p, p.size - 1), g1OffCurve),
      sp1("a public value flipped", f.vkey, flip(f.publicValues, 0), p, failed),
      sp1("another program key", flip(f.vkey, 31), f.publicValues, p, failed),
      sp1("another program's proof", shielded.vkey, shielded.publicValues, p, failed),
      sp1("a wrong selector", f.vkey, f.publicValues, flip(p, 0), rejected(Framing.Selector)),
      sp1("a non-zero exit code", f.vkey, f.publicValues, setWord(p, 0, 1), rejected(Framing.ExitCode)),
      sp1("a wrong VK root", f.vkey, f.publicValues, setWord(p, 1, wordAt(p, 1) + 1), rejected(Framing.VkRoot)),
      sp1("A off the curve", f.vkey, f.publicValues, setWord(p, 4, (wordAt(p, 4) + 1).mod(Bn254.P)), g1OffCurve),
      sp1(
        "A the identity",
        f.vkey,
        f.publicValues,
        setWord(setWord(p, 3, 0), 4, 0),
        invalid(InvalidReason.Identity(Groth16Error.ProofPoint.A))
      ),
      sp1("B outside the subgroup", f.vkey, f.publicValues, nonSub, curve(ZkError.PointReason.NotInSubgroup)),
      sp1(
        "A.x equal to p",
        f.vkey,
        f.publicValues,
        setWord(p, 3, Bn254.P),
        malformed(MalformedReason.NonCanonical(Groth16Error.ProofCoordinate.AX))
      ),
      sp1("a program key not in Fr", ByteVector.high(32), f.publicValues, p, invalid(InvalidReason.InputNotInField(0))),
      sp1("a 31-byte program key", f.vkey.drop(1), f.publicValues, p, malformed(MalformedReason.Width(Subject.ProgramVKey, 32, 31))),
      sp1(
        "a proof one byte short",
        f.vkey,
        f.publicValues,
        p.dropRight(1),
        malformed(MalformedReason.Width(Subject.Sp1ProofBytes, 356, 355))
      )
    )
  }

  def render: String =
    Json
      .obj(
        "spec"    -> "docs/specs/zk.md".asJson,
        "version" -> 1.asJson,
        "source" -> "go-ethereum EIP-196/197 precompile vectors and metakit's SP1 v6.1.0 proofs (docs/test-vectors/zk), with dilf4s's own malformed and invalid inputs (ZkVectors)".asJson,
        "add"        -> adds.asJson,
        "mul"        -> muls.asJson,
        "pairing"    -> pairings.asJson,
        "sp1Groth16" -> sp1Groth16.asJson
      )
      .spaces2 + "\n"
}

object ZkVectorGen extends IOApp {
  def run(args: List[String]): IO[ExitCode] =
    IO.blocking(Files.write(ZkVectors.path, ZkVectors.render.getBytes(UTF_8))).as(ExitCode.Success)
}

object ZkVectorsSuite extends SimpleIOSuite {
  test("committed zk vectors match the reference implementation") {
    IO.blocking(new String(Files.readAllBytes(ZkVectors.path), UTF_8)).map { committed =>
      expect(
        committed == ZkVectors.render,
        s"${ZkVectors.path} is stale; regenerate with: tools/sbt \"crypto/Test/runMain xyz.kd5ujc.crypto.zk.ZkVectorGen\""
      )
    }
  }
}
