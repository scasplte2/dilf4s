package xyz.kd5ujc.jlvm

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Paths}

import cats.effect.{IO, Resource}
import cats.syntax.all._

import xyz.kd5ujc.accumulators.ValueCommitment
import xyz.kd5ujc.core.canonical.CanonicalValue._
import xyz.kd5ujc.core.canonical.{CanonicalError, CanonicalValue, Cbor, DecodeFailure, ValueKind}
import xyz.kd5ujc.core.hash.{DomainTag, Sha256, TaggedHash}
import xyz.kd5ujc.crypto.sigma.{Secp256k1Group, SigmaError}
import xyz.kd5ujc.jlvm.JlvmError.{ArithmeticReason, CryptoReason, TypeReason}

import io.circe.syntax._
import io.circe.{Decoder, Json}
import scodec.bits.ByteVector
import weaver.{Expectations, IOSuite}

/**
 * shared/vectors/zk_jlvm_v1.json (docs/specs/zk-jlvm.md) against the reference: each call's statement, computed here
 * from its texts with the Scala JLVM, ValueCommitment and tagged hashing, is the file's, and its public values are that
 * statement's canonical CBOR (through the generated codec). Each pinned SP1 Groth16 proof verifies through the JLVM's
 * own `groth16_verify` under the guest's key, so a JLVM program verifies a proved JLVM call, and claims nothing else.
 */
object ZkJlvmVectorsSuite extends IOSuite {

  /** A call as the file writes it: its byte fields are hex text until they are read. */
  final case class RawCall(
    name:         String,
    program:      String,
    data:         String,
    env:          Option[Map[String, String]],
    gasLimit:     Long,
    statement:    Json,
    publicValues: String,
    proofBytes:   Option[String]
  )
  final case class RawFile(programVKey: String, calls: List[RawCall])

  given Decoder[RawCall] =
    Decoder.forProduct8("name", "program", "data", "env", "gasLimit", "statement", "publicValues", "proofBytes")(RawCall.apply)
  given Decoder[RawFile] = Decoder.forProduct2("programVKey", "calls")(RawFile.apply)

  final case class Call(
    name:         String,
    program:      String,
    data:         String,
    env:          Option[Map[String, String]],
    gasLimit:     Long,
    statement:    Json,
    publicValues: ByteVector,
    proofBytes:   Option[ByteVector]
  )
  final case class File(programVKey: ByteVector, calls: List[Call])

  /**
   * The file's byte fields read once, before any is indexed: the program key is 32 bytes and each call's public values
   * are non-empty (the tests flip their last byte), or a [[FixtureShape]] names the call, by index, and the field.
   */
  def resolve(raw: RawFile): Either[FixtureShape, File] = {
    def hex(call: Option[Int], field: ZkJlvmField)(t: String) =
      FixtureHex.digits(t).toRight(FixtureShape.ZkJlvmHex(call, field))
    for {
      key <- hex(None, ZkJlvmField.ProgramVKey)(raw.programVKey)
      _   <- Either.cond(key.size == 32L, (), FixtureShape.ZkJlvmWidth(ZkJlvmField.ProgramVKey, 32L, key.size))
      calls <- raw.calls.zipWithIndex.traverse {
        case (c, i) =>
          for {
            values <- hex(Some(i), ZkJlvmField.PublicValues)(c.publicValues)
            _      <- Either.cond(values.nonEmpty, (), FixtureShape.ZkJlvmEmpty(i, ZkJlvmField.PublicValues))
            proof  <- c.proofBytes.traverse(hex(Some(i), ZkJlvmField.ProofBytes))
          } yield Call(c.name, c.program, c.data, c.env, c.gasLimit, c.statement, values, proof)
      }
    } yield File(key, calls)
  }

  type Res = (Jlvm, File)

  private val path = Paths.get("shared", "vectors", "zk_jlvm_v1.json")

  def sharedResource: Resource[IO, Res] =
    Resource.eval(
      (
        Jlvm.load[IO],
        IO.blocking(new String(Files.readAllBytes(path), UTF_8))
          .flatMap(t => io.circe.parser.decode[RawFile](t).liftTo[IO])
          .flatMap(raw => resolve(raw).leftMap(JlvmFixtureFailure(_)).liftTo[IO])
      ).tupled
    )

  private def tag(t: String): TaggedHash[Sha256] = TaggedHash[Sha256](DomainTag.literal(t))

  private def commitment(v: CanonicalValue): ByteVector =
    ByteVector(JlvmFixtureFailure.value(ValueCommitment.bytes(v)).toArray)

  private def digest(t: String, v: CanonicalValue): ByteVector = tag(t)(commitment(v)).bytes

  private def right[E <: JlvmFixtureFailure.Refusal, A](e: Either[E, A]): A = JlvmFixtureFailure.value(e)

  /** The bindings' digest: each binding's digest of `cbor(name) || commit(value)`, in UTF-8 byte order of the names. */
  private def bindings(env: Map[String, CanonicalValue]): ByteVector = {
    val ordered = env.toList.sortBy(_._1.getBytes(UTF_8).toSeq.map(_ & 0xff))(using Ordering.Implicits.seqOrdering)
    val each = ordered.map {
      case (n, v) =>
        tag("dilf4s/zk/jlvm/binding/v1")(ByteVector(right(Cbor.encode(right(CanonicalValue.text(n)))).toArray) ++ commitment(v)).bytes
    }
    tag("dilf4s/zk/jlvm/bindings/v1")(each.foldLeft(ByteVector.empty)(_ ++ _)).bytes
  }

  /**
   * The statement of a call by the spec alone, as the file writes it (digests in hex), and as its canonical value, with
   * the call's refusal, if it is refused, before it is projected to the statement's fields.
   */
  private def statement(jlvm: Jlvm, c: Call): (Json, CanonicalValue, Option[JlvmError]) = {
    val program = right(Parser.parse(c.program))
    val data = right(JsonSurface.parse(c.data))
    val env = c.env.getOrElse(Map.empty).map { case (k, v) => k -> right(JsonSurface.parse(v)) }
    val o = jlvm.evaluate(program, data, env, Config(limit = GasLimit(Gas(c.gasLimit))))
    val id = right(Parser.id[Sha256](program)).bytes
    val (input, binds) = (digest("dilf4s/zk/jlvm/input/v1", data), bindings(env))
    val (outcomeJson, outcomeValue) = o.result match {
      case Right(v) =>
        val d = digest("dilf4s/zk/jlvm/result/v1", v)
        (Json.obj("result" -> d.toHex.asJson), right(CanonicalValue.map(List("result" -> CanonicalValue.bytes(d)))))
      case Left(e) =>
        val fields = List("error" -> e.kind.wire.asJson) ++ e.site.map(s => "op" -> s.wire.asJson) ++
          JlvmVectors.cause(e).map("cause" -> _)
        val cause = JlvmVectors.causeValue(e).map { c =>
          "cause" -> right(xyz.kd5ujc.models.jlvm_vectors.JlvmCause.codec.encode(c))
        }
        val value = List("error" -> right(CanonicalValue.text(e.kind.wire))) ++
          e.site.map(s => "op" -> right(CanonicalValue.text(s.wire))) ++ cause
        (Json.fromFields(fields), right(CanonicalValue.map(value)))
    }
    val n = (x: Long) => right(CanonicalValue.int(BigInt(x)))
    val json = Json.obj(
      "language" -> Program.Version.asJson,
      "schedule" -> GasSchedule.Latest.version.asJson,
      "program"  -> id.toHex.asJson,
      "input"    -> input.toHex.asJson,
      "bindings" -> binds.toHex.asJson,
      "gasLimit" -> c.gasLimit.asJson,
      "gasUsed"  -> o.gasUsed.value.asJson,
      "outcome"  -> outcomeJson
    )
    val value = right(
      CanonicalValue.map(
        List(
          "version"  -> n(1),
          "language" -> n(Program.Version.toLong),
          "schedule" -> n(GasSchedule.Latest.version.toLong),
          "program"  -> CanonicalValue.bytes(id),
          "input"    -> CanonicalValue.bytes(input),
          "bindings" -> CanonicalValue.bytes(binds),
          "gasLimit" -> n(c.gasLimit),
          "gasUsed"  -> n(o.gasUsed.value),
          "outcome"  -> outcomeValue
        )
      )
    )
    (json, value, o.result.left.toOption)
  }

  /** The file's calls, by name, and the one of them with a pinned SP1 Groth16 proof. */
  private val callNames = Vector(
    "contract multisig_wallet: 2 of 3 owners sign",
    "contract multisig_wallet: an unrecoverable signature is an error",
    "contract erc721: mint with too little gas",
    "contract threshold_treasury: 2 of 3 sign",
    "contract vesting: release at 1333",
    "metakit HexOpsSuite: hex_to_int rejects a non-string argument (integer 5)",
    "metakit JsonLogicSpec: division by zero should throw error for integer division",
    "metakit gas vector 203"
  )
  private val provedNames = Vector("contract multisig_wallet: 2 of 3 owners sign")

  /** The refused calls, by name, and each one's whole refusal; every other call has a result. */
  private val refusals: Map[String, JlvmError] = Map(
    "contract multisig_wallet: an unrecoverable signature is an error" -> JlvmError.Crypto(Op.Ecrecover, CryptoReason.NoRecoveredKey),
    "contract erc721: mint with too little gas"                        -> JlvmError.OutOfGas(534L, 500L),
    "metakit HexOpsSuite: hex_to_int rejects a non-string argument (integer 5)" ->
    JlvmError.Type(Op.HexToInt, TypeReason.Expected(Vector(ValueKind.Bytes, ValueKind.Text), ValueKind.Int)),
    "metakit JsonLogicSpec: division by zero should throw error for integer division" ->
    JlvmError.Arithmetic(Op.Div, ArithmeticReason.DivisionByZero),
    "metakit gas vector 203" -> JlvmError.Crypto(
      Op.SigmaVerify,
      CryptoReason.Refused(
        CryptoCause.Sigma(SigmaError.InvalidPoint(SigmaError.PointRole.PublicKey, Secp256k1Group.DecodeError.WrongSize(64L, 33)))
      )
    )
  )

  test("each statement is its call's, each refusal is exact, and the public values are its canonical CBOR") {
    case (jlvm, file) =>
      IO {
        file.calls.foldLeft(expect.same(callNames, file.calls.map(_.name).toVector).and(expect.same(5, refusals.size))) { (acc, c) =>
          val (json, value, refusal) = statement(jlvm, c)
          val decoded = right(Cbor.decode(c.publicValues))
          val generated = xyz.kd5ujc.models.zk_jlvm.ZkJlvmStatement.codec
          val again = generated.decoder.decode(decoded).flatMap[DecodeFailure | CanonicalError, CanonicalValue](generated.encode(_))
          val encoded = ByteVector(right(Cbor.encode(value)).toArray)
          acc
            .and(expect.same(refusals.get(c.name), refusal))
            .and(expect(c.statement == json, s"${c.name}: the statement is ${json.noSpaces}, the file's ${c.statement.noSpaces}"))
            .and(
              expect(c.publicValues == encoded, s"${c.name}: the public values are ${encoded.toHex}, the file's ${c.publicValues.toHex}")
            )
            .and(expect(again == Right(decoded), s"${c.name}: the generated codec gives $again"))
        }
      }
  }

  private def verify(jlvm: Jlvm, vkey: ByteVector, public: ByteVector, proof: ByteVector): Either[JlvmError, CanonicalValue] =
    Parser
      .parse(s"""{"groth16_verify": ["0x${vkey.toHex}", "0x${public.toHex}", "0x${proof.toHex}"]}""")
      .flatMap(p => jlvm.evaluate(p, CNull, Map.empty, Config()).result)

  test("each pinned Groth16 proof verifies through groth16_verify under the guest's key, and only for its public values") {
    case (jlvm, file) =>
      val proved = file.calls.flatMap(c => c.proofBytes.map(c -> _))
      IO {
        proved.foldLeft(expect.same(provedNames, proved.map(_._1.name).toVector)) {
          case (acc, (c, proof)) =>
            // read at intake: the public values are non-empty and the key 32 bytes
            val flipped = c.publicValues.update(c.publicValues.size - 1, (c.publicValues.last ^ 1).toByte)
            val otherKey = file.programVKey.update(31, (file.programVKey(31) ^ 1).toByte)
            acc
              .and(expect(verify(jlvm, file.programVKey, c.publicValues, proof) == Right(CBool(true)), s"${c.name}: verifies"))
              .and(expect(verify(jlvm, file.programVKey, flipped, proof) == Right(CBool(false)), s"${c.name}: not other bytes"))
              .and(expect(verify(jlvm, otherKey, c.publicValues, proof) == Right(CBool(false)), s"${c.name}: not under another key"))
        }
      }
  }

  test("the file's byte fields are read once, with a typed refusal naming the call and field") {
    case _ =>
      IO {
        def call(values: String, proof: Option[String]) = RawCall("c", "{}", "{}", None, 1L, Json.Null, values, proof)
        val key = "00" * 32
        val cases = Vector(
          RawFile("zz", Nil)      -> FixtureShape.ZkJlvmHex(None, ZkJlvmField.ProgramVKey),
          RawFile("00" * 31, Nil) -> FixtureShape.ZkJlvmWidth(ZkJlvmField.ProgramVKey, 32, 31),
          // 63 digits, which scodec would read as 32 bytes, and upper case, are not fixture hex
          RawFile("0" * 63, Nil)                               -> FixtureShape.ZkJlvmHex(None, ZkJlvmField.ProgramVKey),
          RawFile("AB" * 32, Nil)                              -> FixtureShape.ZkJlvmHex(None, ZkJlvmField.ProgramVKey),
          RawFile(key, List(call("01", None), call("", None))) -> FixtureShape.ZkJlvmEmpty(1, ZkJlvmField.PublicValues),
          RawFile(key, List(call("0g", None)))                 -> FixtureShape.ZkJlvmHex(Some(0), ZkJlvmField.PublicValues),
          RawFile(key, List(call("01", Some("zz"))))           -> FixtureShape.ZkJlvmHex(Some(0), ZkJlvmField.ProofBytes)
        )
        cases
          .foldLeft(expect.same(7, cases.size)) { case (acc, (raw, shape)) => acc.and(expect.same(Left(shape), resolve(raw))) }
          .and(expect.same(Right(ByteVector.low(32)), resolve(RawFile(key, Nil)).map(_.programVKey)))
      }
  }

  test("docs/specs/zk-jlvm.md embeds shared/schemas/zk-jlvm.cddl verbatim") {
    case _ =>
      IO.blocking {
        val read = (p: java.nio.file.Path) => new String(Files.readAllBytes(p), UTF_8)
        val schema = read(Paths.get("shared", "schemas", "zk-jlvm.cddl")).trim
        val blocks = "(?s)```cddl\\n(.*?)```".r.findAllMatchIn(read(Paths.get("docs", "specs", "zk-jlvm.md"))).map(_.group(1).trim).toList
        expect(blocks.contains(schema), "the spec's cddl block is the schema")
      }
  }
}
