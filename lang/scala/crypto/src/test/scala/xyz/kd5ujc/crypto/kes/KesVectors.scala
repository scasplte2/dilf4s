package xyz.kd5ujc.crypto.kes

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Path, Paths}

import cats.effect.{ExitCode, IO, IOApp}

import xyz.kd5ujc.core.hash.{Blake2b256, Sha3_512}
import xyz.kd5ujc.crypto.signing.CryptoError
import xyz.kd5ujc.crypto.{CryptoFixtureFailure, FixtureInvariant, FixtureViolation, WireJson}
import xyz.kd5ujc.models.kes_vectors.{KesCheck, KesConstruction, KesOutcome}

import io.circe.Json
import io.circe.syntax._
import scodec.bits.{ByteVector, hex}
import weaver.SimpleIOSuite

/** Conformance vectors for docs/specs/kes.md: every period of small instances of each construction. */
object KesVectors {
  import KesError.{Inconsistency, MalformedReason, Subject}
  import KesOutcome.{Accepted, Rejected}

  val path: Path = Paths.get("shared", "vectors", "kes_v2.json")
  val seed: ByteVector = ByteVector((0 until 32).map(_.toByte))
  val message: ByteVector = hex"6b6573"

  private def get[A](e: Either[KesRefusal, A]): A = e.left.map(CryptoFixtureFailure(_)).toTry.get

  /**
   * The scheme's own outcome of an operation that signs with a leaf: no row's leaf refuses (a nonce of zero, which no
   * input is known to reach), so a leaf's refusal fails the fixture with it, typed.
   */
  private def own[A](r: Either[KesRefusal, A]): Either[KesError, A] =
    r.left.map {
      case e: KesError                  => e
      case leaf: CryptoError.InvalidKey => get[Nothing](Left(leaf))
    }

  /** Every key from `k0` on, one per period: only the last period's `Exhausted` ends it; any other refusal fails generation. */
  private def chain[K](k0: K, evolve: K => Either[KesRefusal, K], period: K => Long, last: Long): Vector[K] =
    Vector.unfold(Option(k0))(_.map { k =>
      k -> (evolve(k) match {
        case Right(next)                                                     => Some(next)
        case Left(KesError.Exhausted(at)) if at == last && period(k) == last => None
        case Left(e)                                                         => get[Option[K]](Left(e))
      })
    })

  /** One record per period: the encoded key, and the signature on [[message]]. */
  private def periods[K](
    name:   String,
    params: Json,
    last:   Long,
    gen:    ByteVector => Either[KesRefusal, K],
    vk:     K => ByteVector,
    bytes:  K => ByteVector,
    period: K => Long,
    sign:   K => Either[KesRefusal, ByteVector],
    evolve: K => Either[KesRefusal, K]
  ): Json = {
    val k0 = get(gen(seed))
    val keys = chain(k0, evolve, period, last)
    Json.obj(
      "construction" -> name.asJson,
      "parameters"   -> params,
      "seed"         -> seed.toHex.asJson,
      "message"      -> message.toHex.asJson,
      "verifyingKey" -> vk(k0).toHex.asJson,
      "periods" -> keys.map { k =>
        Json.obj("period" -> period(k).asJson, "key" -> bytes(k).toHex.asJson, "signature" -> get(sign(k)).toHex.asJson)
      }.asJson
    )
  }

  /**
   * One construction's operations, over bytes, for the refusal rows, and the inconsistencies its period-0 key loaded at
   * period 1, and its last key loaded at period 0, are refused with.
   */
  final case class Ops(
    construction: KesConstruction,
    parameters:   Json,
    total:        Long,
    generate:     ByteVector => Either[KesRefusal, ?],
    keyAt:        Long => ByteVector,
    load:         (ByteVector, Long) => Either[KesError, ?],
    evolve:       (ByteVector, Long) => Either[KesRefusal, ?],
    vk:           ByteVector,
    signatureAt:  Long => ByteVector,
    verify:       (ByteVector, Long, ByteVector, ByteVector) => Either[KesError, Boolean],
    firstAtOne:   Inconsistency,
    lastAtZero:   Inconsistency
  )

  /** An operation's whole outcome: its exact refusal, or acceptance (verification also `rejected`). */
  private type Outcome = Either[KesError, KesOutcome.Literal]

  private def accepted(r:    Either[KesError, ?]): Outcome = r.map(_ => Accepted)
  private def verdict(r:     Either[KesError, Boolean]): Outcome = r.map(ok => if (ok) Accepted else Rejected)
  private def malformed(r:   MalformedReason): Outcome = Left(KesError.Malformed(r))
  private def width(subject: Subject, expected: Long, actual: Long): Outcome = malformed(MalformedReason.Width(subject, expected, actual))
  private val ok: Outcome = Right(Accepted)
  private val no: Outcome = Right(Rejected)

  /** The vectors pin the outcome whole (a refusal as its wire view), compared before it is rendered. */
  private def refusal(
    name:         String,
    check:        KesCheck,
    construction: KesConstruction,
    parameters:   Json,
    fields:       List[(String, Json)],
    expected:     Outcome
  )(
    actual: Outcome
  ): Json = {
    FixtureViolation.ensure(actual == expected, FixtureInvariant.Kes(construction, check, expected, actual))
    Json.obj(
      (List(
        "name"         -> name.asJson,
        "check"        -> check.wire.asJson,
        "construction" -> construction.wire.asJson,
        "parameters"   -> parameters
      ) ++
      fields :+ ("outcome" -> actual.fold(WireJson.refusal(_), _.wire.asJson)))*
    )
  }

  /** The parameter checks: each height alone, and the two heights of a product together, are at most 30. */
  private def parameterRows: List[Json] = {
    def sum(height: Int, expected: Outcome) =
      refusal(
        s"height-$height",
        KesCheck.Parameters,
        KesConstruction.Dilf4sSum,
        Json.obj("hash" -> "BLAKE2b-256".asJson, "height" -> height.asJson),
        Nil,
        expected
      )(
        accepted(KesSum[Blake2b256](height))
      )
    def product(sup: Int, sub: Int, expected: Outcome) =
      refusal(
        s"heights-$sup-$sub",
        KesCheck.Parameters,
        KesConstruction.Dilf4sProduct,
        Json.obj("hash" -> "BLAKE2b-256".asJson, "superHeight" -> sup.asJson, "subHeight" -> sub.asJson),
        Nil,
        expected
      )(accepted(KesProduct[Blake2b256](sup, sub)))
    def cardano(depth: Int, expected: Outcome) =
      refusal(s"depth-$depth", KesCheck.Parameters, KesConstruction.CardanoSum, Json.obj("depth" -> depth.asJson), Nil, expected)(
        accepted(CardanoSumKes(depth))
      )
    def height(h:    Int) = malformed(MalformedReason.Height(h, KesSum.MaxHeight))
    def heights(sup: Int, sub: Int) = malformed(MalformedReason.Heights(sup, sub, KesSum.MaxHeight))
    def depth(d:     Int) = malformed(MalformedReason.Depth(d, CardanoSumKes.MaxDepth))
    List(
      sum(30, ok),
      sum(31, height(31)),
      sum(Int.MaxValue, height(Int.MaxValue)),
      product(15, 15, ok),
      product(0, 30, ok),
      product(1, 30, heights(1, 30)),
      product(30, 1, heights(30, 1)),
      // added as 32-bit integers these wrap: 2^32 - 2 and 2^31, past every bound (issue #92)
      product(Int.MaxValue, Int.MaxValue, heights(Int.MaxValue, Int.MaxValue)),
      product(Int.MaxValue, 1, heights(Int.MaxValue, 1)),
      cardano(7, ok),
      cardano(8, depth(8)),
      cardano(Int.MaxValue, depth(Int.MaxValue))
    )
  }

  /** Every refusal of one construction, and the order of the verifier's checks. */
  private def operationRows(o: Ops): List[Json] = {
    def row(name: String, check: KesCheck, fields: List[(String, Json)], expected: Outcome)(actual: Outcome) =
      refusal(name, check, o.construction, o.parameters, fields, expected)(actual)
    def load(name: String, key: ByteVector, period: Long, expected: Outcome) =
      row(name, KesCheck.Load, List("key" -> key.toHex.asJson, "period" -> period.asJson), expected)(accepted(o.load(key, period)))
    def evolve(name: String, key: ByteVector, period: Long, expected: Outcome) =
      row(name, KesCheck.Evolve, List("key" -> key.toHex.asJson, "period" -> period.asJson), expected)(accepted(own(o.evolve(key, period))))
    def verify(name: String, vk: ByteVector, period: Long, m: ByteVector, sig: ByteVector, expected: Outcome) =
      row(
        name,
        KesCheck.Verify,
        List("verifyingKey" -> vk.toHex.asJson, "message" -> m.toHex.asJson, "signature" -> sig.toHex.asJson, "period" -> period.asJson),
        expected
      )(verdict(o.verify(vk, period, m, sig)))
    val (k0, last) = (o.keyAt(0L), o.keyAt(o.total - 1))
    val sig1 = o.signatureAt(1L)
    val pastTheEnd: Outcome = Left(KesError.PeriodOutOfRange(o.total, 0, o.total))
    val shortKey = width(Subject.SigningKey, k0.size, k0.size - 1)
    val shortVk = width(Subject.VerifyingKey, o.vk.size, o.vk.size - 1)
    val shortSignature = width(Subject.Signature, sig1.size, sig1.size - 1)
    List(
      row("seed-31-bytes", KesCheck.Generate, List("seed" -> seed.take(31).toHex.asJson), width(Subject.Seed, 32, 31))(
        accepted(own(o.generate(seed.take(31))))
      ),
      row("seed-33-bytes", KesCheck.Generate, List("seed" -> (seed :+ 0.toByte).toHex.asJson), width(Subject.Seed, 32, 33))(
        accepted(own(o.generate(seed :+ 0.toByte)))
      ),
      load("period-0", k0, 0L, ok),
      load("short", k0.dropRight(1), 0L, shortKey),
      load("past-the-last-period", k0, o.total, pastTheEnd),
      load("short-and-past-the-last-period", k0.dropRight(1), o.total, shortKey),
      load("period-0-key-at-period-1", k0, 1L, Left(KesError.InconsistentKey(o.firstAtOne))),
      load("last-key-at-period-0", last, 0L, Left(KesError.InconsistentKey(o.lastAtZero))),
      evolve("period-0", k0, 0L, ok),
      evolve("last-period", last, o.total - 1, Left(KesError.Exhausted(o.total - 1))),
      verify("valid", o.vk, 1L, message, sig1, ok),
      verify("other-period", o.vk, 0L, message, sig1, no),
      verify("other-message", o.vk, 1L, hex"6b6574", sig1, no),
      verify("short-key", o.vk.dropRight(1), 1L, message, sig1, shortVk),
      verify("short-signature", o.vk, 1L, message, sig1.dropRight(1), shortSignature),
      verify("past-the-last-period", o.vk, o.total, message, sig1, pastTheEnd),
      // a period is the caller's signed integer, named as given
      verify("negative-period", o.vk, -1L, message, sig1, Left(KesError.PeriodOutOfRange(-1L, 0, o.total))),
      // the key's length, then the signature's, then the period
      verify("short-key-short-signature-past-the-last-period", o.vk.dropRight(1), o.total, message, sig1.dropRight(1), shortVk),
      verify("short-signature-past-the-last-period", o.vk, o.total, message, sig1.dropRight(1), shortSignature)
    )
  }

  private def keys[K](generate: Either[KesRefusal, K], evolve: K => Either[KesRefusal, K], period: K => Long, total: Long): Vector[K] =
    chain(get(generate), evolve, period, total - 1)

  def refusals: List[Json] = {
    val sum = get(KesSum[Blake2b256](2))
    val product = get(KesProduct[Blake2b256](1, 2))
    val cardano = get(CardanoSumKes(2))
    val sumKeys = keys(sum.generate(seed), sum.evolve, _.period, sum.totalPeriods)
    val productKeys = keys(product.generate(seed), product.evolve, _.period, product.totalPeriods)
    val cardanoKeys = keys(cardano.generate(seed), cardano.evolve, _.period, cardano.totalPeriods)
    def at[K](ks: Vector[K], p: Long): K = ks.lift(p.toInt).toRight(FixtureViolation(FixtureInvariant.MissingKesKey(p))).toTry.get
    parameterRows ++ List(
      Ops(
        KesConstruction.Dilf4sSum,
        Json.obj("hash" -> "BLAKE2b-256".asJson, "height" -> 2.asJson),
        sum.totalPeriods,
        sum.generate,
        p => at(sumKeys, p).bytes,
        sum.load,
        (k, p) => sum.load(k, p).flatMap(sum.evolve),
        sum.verifyingKey(at(sumKeys, 0L)),
        p => get(sum.sign(at(sumKeys, p), message)),
        sum.verify,
        Inconsistency.RightSeedState(1, 1),
        Inconsistency.RightSeedState(0, 1)
      ),
      Ops(
        KesConstruction.Dilf4sProduct,
        Json.obj("hash" -> "BLAKE2b-256".asJson, "superHeight" -> 1.asJson, "subHeight" -> 2.asJson),
        product.totalPeriods,
        product.generate,
        p => at(productKeys, p).bytes,
        product.load,
        (k, p) => product.load(k, p).flatMap(product.evolve),
        product.verifyingKey(at(productKeys, 0L)),
        p => get(product.sign(at(productKeys, p), message)),
        product.verify,
        Inconsistency.RightSeedState(1, 1),
        Inconsistency.RightSeedState(0, 1)
      ),
      Ops(
        KesConstruction.CardanoSum,
        Json.obj("depth" -> 2.asJson),
        cardano.totalPeriods,
        cardano.generate,
        p => at(cardanoKeys, p).bytes,
        cardano.load,
        (k, p) => cardano.load(k, p).flatMap(cardano.evolve),
        cardano.verifyingKey(at(cardanoKeys, 0L)),
        p => get(cardano.sign(at(cardanoKeys, p), message)),
        cardano.verify,
        Inconsistency.RightSeedState(1, 1),
        Inconsistency.RightSeedState(0, 2)
      )
    ).flatMap(operationRows) :+ {
      // a product's super tree has its active leaf erased at every period: a seed there is refused before the roots
      val unerased = at(productKeys, 0L).bytes.update(0L, 1.toByte)
      refusal(
        "super-leaf-holding-a-seed",
        KesCheck.Load,
        KesConstruction.Dilf4sProduct,
        Json.obj("hash" -> "BLAKE2b-256".asJson, "superHeight" -> 1.asJson, "subHeight" -> 2.asJson),
        List("key"      -> unerased.toHex.asJson, "period"     -> 0.asJson),
        Left(KesError.InconsistentKey(Inconsistency.LeafNotErased(KesError.TreeRole.Super)))
      )(accepted(product.load(unerased, 0L)))
    }
  }

  def render: String = {
    val sum = get(KesSum[Blake2b256](2))
    val sum512 = get(KesSum[Sha3_512](1))
    val product = get(KesProduct[Blake2b256](1, 2))
    val cardano = get(CardanoSumKes(2))
    Json
      .obj(
        "spec"    -> "docs/specs/kes.md".asJson,
        "version" -> 2.asJson,
        "vectors" -> List(
          periods[sum.Key](
            "dilf4s-sum",
            Json.obj("hash" -> "BLAKE2b-256".asJson, "height" -> 2.asJson),
            sum.totalPeriods - 1,
            sum.generate,
            sum.verifyingKey,
            _.bytes,
            _.period,
            sum.sign(_, message),
            sum.evolve
          ),
          periods[sum512.Key](
            "dilf4s-sum",
            Json.obj("hash" -> "SHA3-512".asJson, "height" -> 1.asJson),
            sum512.totalPeriods - 1,
            sum512.generate,
            sum512.verifyingKey,
            _.bytes,
            _.period,
            sum512.sign(_, message),
            sum512.evolve
          ),
          periods[product.Key](
            "dilf4s-product",
            Json.obj("hash" -> "BLAKE2b-256".asJson, "superHeight" -> 1.asJson, "subHeight" -> 2.asJson),
            product.totalPeriods - 1,
            product.generate,
            product.verifyingKey,
            _.bytes,
            _.period,
            product.sign(_, message),
            product.evolve
          ),
          periods[cardano.Key](
            "cardano-sum",
            Json.obj("depth" -> 2.asJson),
            cardano.totalPeriods - 1,
            cardano.generate,
            cardano.verifyingKey,
            _.bytes,
            _.period,
            cardano.sign(_, message),
            cardano.evolve
          )
        ).asJson,
        "refusals" -> refusals.asJson
      )
      .spaces2 + "\n"
  }
}

object KesVectorGen extends IOApp {
  def run(args: List[String]): IO[ExitCode] = IO(Files.write(KesVectors.path, KesVectors.render.getBytes(UTF_8))).as(ExitCode.Success)
}

object KesVectorsSuite extends SimpleIOSuite {
  test("committed KES vectors match the reference implementation") {
    IO(new String(Files.readAllBytes(KesVectors.path), UTF_8)).map { committed =>
      expect(
        committed == KesVectors.render,
        s"${KesVectors.path} is stale; regenerate with: tools/sbt \"crypto/Test/runMain xyz.kd5ujc.crypto.kes.KesVectorGen\""
      )
    }
  }
}
