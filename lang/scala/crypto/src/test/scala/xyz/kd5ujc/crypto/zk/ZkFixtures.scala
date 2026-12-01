package xyz.kd5ujc.crypto.zk

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Paths}

import xyz.kd5ujc.crypto.{FixtureHex, FixtureInvariant, FixtureViolation}

import io.circe.{Json, parser}
import scodec.bits.ByteVector

/**
 * The zk fixtures under docs/test-vectors/zk, each read on request and nothing read eagerly: go-ethereum's
 * EIP-196/197 corpora and metakit's SP1 proofs. A file that is not what it should be fails with circe's own failure
 * for its JSON shape, or a [[FixtureViolation]] naming the fixture, row and field.
 */
object ZkFixtures {

  /** A committed fixture that does not parse or decode fails with circe's own failure. */
  private def get[A](e: Either[io.circe.Error, A]): A = e.toTry.get

  private def read(name: String): Json =
    get(parser.parse(new String(Files.readAllBytes(Paths.get("docs", "test-vectors", "zk", name)), UTF_8)))

  /** go-ethereum's corpora and their row counts: each is replayed whole. */
  enum GethCorpus(val file: String, val rows: Int) {
    case Add extends GethCorpus("bn256Add", 16)
    case Mul extends GethCorpus("bn256ScalarMul", 19)
    case Pairing extends GethCorpus("bn256Pairing", 14)
  }

  /** A go-ethereum row's hex fields. */
  enum GethField(val name: String) {
    case Input extends GethField("Input")
    case Expected extends GethField("Expected")
  }

  /**
   * go-ethereum's precompile vectors as (name, input, expected output), every row of the corpus, each hex field in
   * lowercase digit pairs; the precompiles zero-pad short input, which callers apply.
   */
  def geth(corpus: GethCorpus): List[(String, ByteVector, ByteVector)] = gethOf(corpus, read(s"${corpus.file}.json"))

  /** [[geth]] of a corpus's JSON. */
  def gethOf(corpus: GethCorpus, json: Json): List[(String, ByteVector, ByteVector)] = {
    val rows = get(json.as[List[Json]]).zipWithIndex.map {
      case (m, row) =>
        def hx(field: GethField) =
          FixtureHex
            .digits(get(m.hcursor.get[String](field.name)))
            .toRight(FixtureViolation(FixtureInvariant.GethHex(corpus, row, field)))
            .toTry
            .get
        (get(m.hcursor.get[String]("Name")), hx(GethField.Input), hx(GethField.Expected))
    }
    FixtureViolation.ensure(rows.size == corpus.rows, FixtureInvariant.GethRows(corpus, rows.size))
    rows
  }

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

  /** An SP1 proof: a 32-byte program key, non-empty public values, and the wrapper's proof bytes. */
  final case class Sp1Proof(vkey: ByteVector, publicValues: ByteVector, proofBytes: ByteVector)

  /**
   * An SP1 fixture, its fields (`0x` and lowercase digit pairs) checked before any is read by position: the program
   * key and proof bytes at their exact widths, the public values non-empty.
   */
  def sp1Proof(which: Sp1Fixture): Sp1Proof = sp1ProofOf(which, read(which.file))

  /** [[sp1Proof]] of a fixture's JSON. */
  def sp1ProofOf(which: Sp1Fixture, json: Json): Sp1Proof = {
    val c = json.hcursor
    def hx(field: Sp1Field) =
      FixtureHex
        .prefixed(get(c.get[String](field.name)))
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
}
