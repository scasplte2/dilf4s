package xyz.kd5ujc.crypto.kes

import xyz.kd5ujc.core.canonical.ByteSource
import xyz.kd5ujc.core.hash.{Blake2b256, Digest, HashAlgorithm, Hasher}
import xyz.kd5ujc.crypto.kes.KesError.{Inconsistency, MalformedReason, Subject, TreeRole}
import xyz.kd5ujc.models.crypto_errors.KesErrorKind
import xyz.kd5ujc.test.fixture

import scodec.bits.{ByteVector, hex}
import weaver.{Expectations, SimpleIOSuite}

/** The KES refusals with their exact structured payloads: what was refused, its widths and bounds, and where keys disagree. */
object KesErrorSuite extends SimpleIOSuite {

  /** A 20-byte hash, shorter than the constructions accept; it is refused before it digests anything. */
  sealed trait Short20
  private given Hasher[Short20] = new Hasher[Short20] {
    val algorithm: HashAlgorithm = HashAlgorithm.Sha256
    val outputSize: Long = 20L
    val blockSize: Long = 64L
    def digestOf(source: ByteSource): Digest[Short20] = Digest.fromBytes[Short20](ByteVector.low(20))(using this).toOption.get
  }

  private val seed: ByteVector = ByteVector((0 until 32).map(_.toByte))
  private val message: ByteVector = hex"6b6573"

  private def flip(b:         ByteVector, i: Long): ByteVector = b.update(i, (b(i) ^ 1).toByte)
  private def malformed(r:    MalformedReason): Either[KesError, Nothing] = Left(KesError.Malformed(r))
  private def inconsistent(r: Inconsistency): Either[KesError, Nothing] = Left(KesError.InconsistentKey(r))
  private def width(s: Subject, expected: Long, actual: Long): Either[KesError, Nothing] =
    malformed(MalformedReason.Width(s, expected, actual))

  pureTest("parameters are refused with the value given and the exact bound") {
    expect
      .same(malformed(MalformedReason.Height(31, 30)), KesSum[Blake2b256](31))
      .and(expect.same(malformed(MalformedReason.Height(-1, 30)), KesSum[Blake2b256](-1)))
      .and(expect.same(malformed(MalformedReason.Heights(1, 30, 30)), KesProduct[Blake2b256](1, 30)))
      .and(expect.same(malformed(MalformedReason.Heights(-1, 0, 30)), KesProduct[Blake2b256](-1, 0)))
      .and(
        expect.same(malformed(MalformedReason.Heights(Int.MaxValue, Int.MaxValue, 30)), KesProduct[Blake2b256](Int.MaxValue, Int.MaxValue))
      )
      .and(expect.same(malformed(MalformedReason.Depth(8, 7)), CardanoSumKes(8)))
      .and(expect.same(malformed(MalformedReason.Depth(-1, 7)), CardanoSumKes(-1)))
      .and(expect.same(malformed(MalformedReason.HashOutput(20, 32)), KesSum[Short20](1)))
      .and(expect.same(malformed(MalformedReason.HashOutput(20, 32)), KesProduct[Short20](1, 1)))
  }

  /** One construction's refusals of widths and periods, from its period-0 key. */
  private def bounds(
    generate:        ByteVector => Either[KesRefusal, ByteVector],
    load:            (ByteVector, Long) => Either[KesError, ?],
    verify:          (ByteVector, Long, ByteVector, ByteVector) => Either[KesError, Boolean],
    vk:              ByteVector,
    signature:       ByteVector,
    keyLength:       Long,
    signatureLength: Long,
    total:           Long
  ): Expectations = {
    val key = generate(seed).toOption.get
    expect
      .same(width(Subject.Seed, 32, 31), generate(seed.take(31)))
      .and(expect.same(width(Subject.Seed, 32, 33), generate(seed :+ 0.toByte)))
      .and(expect.same(width(Subject.SigningKey, keyLength, keyLength - 1), load(key.dropRight(1), 0)))
      .and(expect.same(Left(KesError.PeriodOutOfRange(total, 0, total)), load(key, total)))
      .and(expect.same(Left(KesError.PeriodOutOfRange(-1, 0, total)), load(key, -1)))
      .and(expect.same(width(Subject.VerifyingKey, 32, 31), verify(vk.dropRight(1), 0, message, signature)))
      .and(expect.same(width(Subject.Signature, signatureLength, signatureLength - 1), verify(vk, 0, message, signature.dropRight(1))))
      .and(expect.same(Left(KesError.PeriodOutOfRange(total, 0, total)), verify(vk, total, message, signature)))
  }

  pureTest("widths and periods name the refused part, the exact widths and the period's bound, in every construction") {
    val sum = KesSum[Blake2b256](2).toOption.get
    val product = KesProduct[Blake2b256](1, 2).toOption.get
    val cardano = CardanoSumKes(2).toOption.get
    val (s0, p0, c0) = (sum.generate(seed).toOption.get, product.generate(seed).toOption.get, cardano.generate(seed).toOption.get)
    bounds(
      sum.generate(_).map(_.bytes),
      sum.load,
      sum.verify,
      sum.verifyingKey(s0),
      sum.sign(s0, message).toOption.get,
      sum.keyLength,
      sum.signatureLength,
      4
    ).and(
      bounds(
        product.generate(_).map(_.bytes),
        product.load,
        product.verify,
        product.verifyingKey(p0),
        product.sign(p0, message).toOption.get,
        product.keyLength,
        product.signatureLength,
        8
      )
    ).and(
      bounds(
        cardano.generate(_).map(_.bytes),
        cardano.load,
        cardano.verify,
        cardano.verifyingKey(c0),
        cardano.sign(c0, message).fixture,
        cardano.signingKeyLength,
        cardano.signatureLength,
        4
      )
    ).and(expect.same(Left(KesError.PeriodOutOfRange(4, 0, 4)), sum.evolveTo(s0, 4)))
      .and(expect.same(Left(KesError.PeriodOutOfRange(1, 2, 4)), sum.evolveTo(s0, 2).flatMap(sum.evolveTo(_, 1))))
      .and(expect.same(Left(KesError.Exhausted(3)), sum.evolveTo(s0, 3).flatMap(sum.evolve)))
  }

  pureTest("Cardano keys whose parts disagree name the inconsistency, its period and height") {
    val cardano = CardanoSumKes(2).toOption.get
    val k0 = cardano.generate(seed).toOption.get
    val k3 = cardano.evolveTo(k0, 3).toOption.get
    // sk(2) = sk(1) (128 bytes: sk(0) || r1 || vk0 || vk1) || r1 || vk0 || vk1
    val corruptRightSeed = cardano.load(flip(k0.bytes, 32), 0).flatMap(cardano.evolve)
    expect
      .same(inconsistent(Inconsistency.RightSeedState(1, 1)), cardano.load(k0.bytes, 1))
      .and(expect.same(inconsistent(Inconsistency.RightSeedState(0, 2)), cardano.load(k3.bytes, 0)))
      .and(expect.same(inconsistent(Inconsistency.ActiveSubtree(2)), cardano.load(flip(k0.bytes, 160), 0)))
      .and(expect.same(inconsistent(Inconsistency.RightSeed(1)), corruptRightSeed))
  }

  pureTest("dilf4s keys whose parts disagree name the inconsistency, its period and height") {
    val sum = KesSum[Blake2b256](2).toOption.get
    val one = KesSum[Blake2b256](1).toOption.get
    val leaf = KesSum[Blake2b256](0).toOption.get
    val product = KesProduct[Blake2b256](1, 1).toOption.get
    val k0 = sum.generate(seed).toOption.get
    val k3 = sum.evolveTo(k0, 3).toOption.get
    // height 1: leaf (seed || vk, 64 bytes) || right seed || left root || right root
    val h1 = one.generate(seed).toOption.get.bytes
    val p0 = product.generate(seed).toOption.get.bytes
    expect
      .same(inconsistent(Inconsistency.RightSeedState(1, 1)), sum.load(k0.bytes, 1))
      .and(expect.same(inconsistent(Inconsistency.RightSeedState(0, 1)), sum.load(k3.bytes, 0)))
      .and(expect.same(inconsistent(Inconsistency.LeafKey), leaf.load(flip(leaf.generate(seed).toOption.get.bytes, 32), 0)))
      .and(expect.same(inconsistent(Inconsistency.ActiveSubtree(1)), one.load(flip(h1, 96), 0)))
      .and(expect.same(inconsistent(Inconsistency.RightSeed(1)), one.load(flip(h1, 64), 0).flatMap(one.evolve)))
      .and(expect.same(inconsistent(Inconsistency.UncertifiedSubtree), product.load(flip(p0, p0.size - 1), 0)))
      .and(expect.same(inconsistent(Inconsistency.LeafNotErased(TreeRole.Super)), product.load(flip(p0, 0), 0)))
  }

  pureTest("each case has its generated kind, and presentation renders what was refused and where keys disagree") {
    val cases = Vector(
      KesError.Malformed(MalformedReason.Width(Subject.Seed, 32, 0)),
      KesError.PeriodOutOfRange(4, 0, 4),
      KesError.Exhausted(3),
      KesError.InconsistentKey(Inconsistency.ErasedLeaf(TreeRole.Sub))
    )
    expect
      .same(KesErrorKind.values.toVector, cases.map(_.kind))
      .and(expect.same("KES seed: expected 32 bytes, got 0", cases.head.message))
      .and(expect.same("the sub leaf is erased", cases.last.message))
      .and(expect.same("period 1 is outside [2, 4)", KesError.PeriodOutOfRange(1, 2, 4).message))
      .and(
        expect.same(
          "the super leaf holds a seed it must have erased",
          KesError.InconsistentKey(Inconsistency.LeafNotErased(TreeRole.Super)).message
        )
      )
      .and(expect.same("the active leaf is erased", KesError.InconsistentKey(Inconsistency.ErasedLeaf(TreeRole.Sum)).message))
      .and(
        expect.same(
          "KES heights: expected non-negative heights summing to at most 30, got (1, 30)",
          KesError.Malformed(MalformedReason.Heights(1, 30, 30)).message
        )
      )
      .and(
        expect.same(
          "KES hash: the hash has a 20-byte output; at least 32 required",
          KesError.Malformed(MalformedReason.HashOutput(20, 32)).message
        )
      )
      .and(
        expect.same(
          "right seed state does not match period 1 at height 1",
          KesError.InconsistentKey(Inconsistency.RightSeedState(1, 1)).message
        )
      )
  }
}
