package xyz.kd5ujc.jlvm

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path, Paths}

import cats.effect.{ExitCode, IO, IOApp}

import xyz.kd5ujc.core.canonical.CanonicalValue._
import xyz.kd5ujc.core.canonical.{CanonicalValue, ValueKind}
import xyz.kd5ujc.jlvm.JlvmError.{Role, TypeReason}
import xyz.kd5ujc.jlvm.OpCoverageCases.{Case, Row, probe}
import xyz.kd5ujc.test.{absent, fixture, unexpected}

import io.circe.Json
import scodec.bits.ByteVector

import ProofFixtures._

/**
 * Writes `vectors/jlvm_curve_cases.json`: an `R` of mixed order under `ed25519_verify_strict`, and the curve operations
 * with faults in two arguments, which pin whose fault is refused first. Each row's outcome is stated here from jlvm.md
 * §6 and the reference is held to it before the row is written. The file regenerates identically
 * (`GeneratedInputsSuite` checks it): `tools/sbt "jlvm/Test/runMain xyz.kd5ujc.jlvm.CurveCases"`, then `JlvmVectorGen`.
 */
object CurveCases extends IOApp {

  val path: Path = Paths.get("lang", "scala", "jlvm", "src", "test", "resources", "vectors", "jlvm_curve_cases.json")

  private val number: CanonicalValue = CInt(1)
  private val text: CanonicalValue = CanonicalValue.text("ab").fixture
  private def zeros(n: Int): CanonicalValue = CBytes(ByteVector.fill(n.toLong)(0))

  private def kind(op: Op, expected: ValueKind, actual: ValueKind, role: Role): JlvmError =
    JlvmError.Type(op, TypeReason.Expected(Vector(expected), actual, role))

  /** An argument that is not bytes: the number and the text are told apart by the kind the refusal names. */
  private def notBytes(name: String, op: Op, actual: ValueKind, role: Role, args: CanonicalValue*): Row =
    Row(probe(name, op, args*), Left(kind(op, ValueKind.Bytes, actual, role)))

  /** `signing_v4.json`'s `mixed-order-r`, the same signature under every rule, here under the strict one: canonical, not of small order, and valid with the cofactor. */
  def mixedOrder(signing: Json): Row = {
    val row = signing.hcursor
      .downField("verification")
      .as[List[Json]]
      .fixture
      .find(_.hcursor.get[String]("name").fixture == "mixed-order-r")
      .getOrElse(absent("signing_v4.json: mixed-order-r"))
    def field(k: String): CanonicalValue = CBytes(hex(str(row.hcursor.downField(k))))
    Row(
      probe(
        "an R of mixed order verifies: the equation takes the cofactor",
        Op.Ed25519VerifyStrict,
        field("verifyingKey"),
        field("message"),
        field("signature")
      ),
      Right(True)
    )
  }

  /** Every argument's kind before any width, in argument order. */
  val signatures: List[Row] =
    List(Op.Ed25519Verify, Op.Ed25519VerifyStrict, Op.Secp256k1Verify, Op.Bip340Verify, Op.BlsVerify, Op.SchnorrVerify).flatMap(op =>
      List(
        notBytes(
          "a number for the key and text for the message: the key's kind first",
          op,
          ValueKind.Int,
          Role.Argument,
          number,
          text,
          zeros(64)
        ),
        notBytes(
          "a number for the message and text for the signature: the message's kind first",
          op,
          ValueKind.Int,
          Role.Argument,
          zeros(32),
          number,
          text
        ),
        notBytes(
          "a 1-byte key and text for the signature: every kind before any width",
          op,
          ValueKind.Text,
          Role.Argument,
          zeros(1),
          zeros(32),
          text
        )
      )
    ) ++ List(
      notBytes(
        "a number for the digest and text for the signature: the digest's kind first",
        Op.Ecrecover,
        ValueKind.Int,
        Role.Argument,
        number,
        text
      ),
      notBytes(
        "a 31-byte digest and text for the signature: every kind before any width",
        Op.Ecrecover,
        ValueKind.Text,
        Role.Argument,
        zeros(31),
        text
      )
    )

  /** The keys' array, then each key's kind, the message's and the signature's, all before any width. */
  val blsAggregate: List[Row] = {
    val op = Op.BlsAggregateVerify
    val short = a(zeros(1))
    List(
      Row(
        probe("text for the keys and a number for the message: the keys' kind first", op, text, number, zeros(96)),
        Left(kind(op, ValueKind.Array, ValueKind.Text, Role.Keys))
      ),
      notBytes(
        "a number among the keys and text for the message: the key's kind first",
        op,
        ValueKind.Int,
        Role.Argument,
        a(number),
        text,
        zeros(96)
      ),
      notBytes(
        "a number for the message and text for the signature: the message's kind first",
        op,
        ValueKind.Int,
        Role.Argument,
        a(zeros(48)),
        number,
        text
      ),
      notBytes(
        "a 1-byte key and a number for the message: every kind before any width",
        op,
        ValueKind.Int,
        Role.Argument,
        short,
        number,
        zeros(96)
      ),
      notBytes(
        "a 1-byte key and text for the signature: every kind before any width",
        op,
        ValueKind.Text,
        Role.Argument,
        short,
        zeros(32),
        text
      ),
      notBytes(
        "a 1-byte key, then a number among the keys: every kind before any width",
        op,
        ValueKind.Int,
        Role.Argument,
        a(zeros(1), number),
        zeros(32),
        zeros(96)
      )
    )
  }

  /** Each argument whole, its kind and then its width, before the next. */
  val zk: List[Row] =
    List(
      notBytes(
        "a number for alpha and a 1-byte proof: alpha's kind first",
        Op.EcvrfVerify,
        ValueKind.Int,
        Role.Alpha,
        zeros(32),
        number,
        zeros(1)
      ),
      notBytes(
        "a number for alpha and text for the proof: alpha's kind first",
        Op.EcvrfVerify,
        ValueKind.Int,
        Role.Alpha,
        zeros(32),
        number,
        text
      ),
      Row(
        probe("a 31-byte key and a number for alpha: the key's width first", Op.EcvrfVerify, zeros(31), number, zeros(80)),
        Left(JlvmError.Crypto(Op.EcvrfVerify, JlvmError.CryptoReason.ByteWidth(Role.PublicKey, 32, 31)))
      ),
      notBytes(
        "a number for the public values and text for the proof: the public values' kind first",
        Op.Groth16Verify,
        ValueKind.Int,
        Role.PublicValues,
        zeros(32),
        number,
        text
      ),
      Row(
        probe("a 31-byte key and a number for the public values: the key's width first", Op.Groth16Verify, zeros(31), number, zeros(1)),
        Left(JlvmError.Crypto(Op.Groth16Verify, JlvmError.CryptoReason.ByteWidth(Role.Vkey, 32, 31)))
      ),
      Row(
        probe("a 1-byte first point and a number for the second: the first's width first", Op.Bn254Add, zeros(1), number),
        Left(JlvmError.Crypto(Op.Bn254Add, JlvmError.CryptoReason.ByteWidth(Role.A, 64, 1)))
      ),
      Row(
        probe("a 1-byte point and a number for the scalar: the point's width first", Op.Bn254Mul, zeros(1), number),
        Left(JlvmError.Crypto(Op.Bn254Mul, JlvmError.CryptoReason.ByteWidth(Role.Point, 64, 1)))
      ),
      Row(
        probe("a 1-byte G1 point and a number for the G2 point: the G1 point's width first", Op.Bn254Pairing, a(a(zeros(1), number))),
        Left(JlvmError.Crypto(Op.Bn254Pairing, JlvmError.CryptoReason.ByteWidth(Role.PairG1(0), 64, 1)))
      ),
      Row(
        probe(
          "a 1-byte G1 point in the first pair, then a number: the first pair whole first",
          Op.Bn254Pairing,
          a(zeros(1), zeros(1)),
          number
        ),
        Left(JlvmError.Crypto(Op.Bn254Pairing, JlvmError.CryptoReason.ByteWidth(Role.PairG1(0), 64, 1)))
      ),
      Row(
        probe("one array of a pair and a number is itself a pair: Type at its G1 point", Op.Bn254Pairing, a(a(zeros(1), zeros(1)), number)),
        Left(kind(Op.Bn254Pairing, ValueKind.Bytes, ValueKind.Array, Role.PairG1(0)))
      )
    )

  def rows(signing: Json): List[Row] = mixedOrder(signing) :: signatures ++ blsAggregate ++ zk

  /** The rows' cases, once the reference gives every one the outcome stated for it. */
  private def checked(jlvm: Jlvm, rows: List[Row]): List[Case] =
    rows.map { r =>
      val got = jlvm.evaluate(Input.Text(r.input.program), Input.Text(JsonSurface.render(r.input.data).fixture), Map.empty, Config()).result
      if (got != r.expected) unexpected(got, r.input.name) else r.input
    }

  /** The file's exact bytes, as this generator writes them. */
  def rendered(jlvm: Jlvm): IO[String] =
    vector("signing_v4.json").map(signing =>
      OpCoverageCases.render(
        "dilf4s: a mixed-order R under ed25519_verify_strict, and the curve operations with faults in two arguments (CurveCases)",
        checked(jlvm, rows(signing))
      )
    )

  def run(args: List[String]): IO[ExitCode] =
    Jlvm
      .reference[IO]
      .flatMap(rendered)
      .flatMap(text => IO.blocking(Files.write(path, text.getBytes(UTF_8))))
      .as(ExitCode.Success)
}
