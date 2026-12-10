package xyz.kd5ujc.crypto.kes

import xyz.kd5ujc.core.hash.Blake2b256
import xyz.kd5ujc.crypto.signing.{CryptoError, Ed25519}
import xyz.kd5ujc.test.fixture

import scodec.bits.{ByteVector, hex}
import weaver.SimpleIOSuite

/**
 * Every KES operation that signs with a leaf returns the leaf signer's refusal of a nonce of zero exactly, as its
 * [[KesRefusal]]: a sum's and Cardano's signature, a product's signature, and a product key's generation and evolution
 * into a new sub tree, which its super leaf certifies. The leaves are Ed25519's own signer whose nonce hash gives zero.
 */
object KesZeroNonceSuite extends SimpleIOSuite {

  private val refused: Either[KesRefusal, Nothing] = Left(new CryptoError.InvalidKey(CryptoError.KeyReason.ZeroNonce))
  private val seed: ByteVector = ByteVector.fill(32)(0x17)
  private val message: ByteVector = hex"6b6573"

  /** Ed25519's leaf signer, its every nonce zero. */
  private val zeroLeaf: KesLeaf.Signer = Ed25519.signSeed(_ => new Array[Byte](64))

  pureTest("a sum's signature is the leaf's refusal; generating and evolving sign nothing") {
    val honest = KesSum[Blake2b256](2).fixture
    val kes = KesSum.withLeaf[Blake2b256](2, zeroLeaf).fixture
    val k0 = kes.generate(seed).fixture
    expect
      .same(refused, kes.sign(k0, message))
      .and(expect.same(refused, kes.evolve(k0).flatMap(kes.sign(_, message))))
      .and(expect.same(honest.generate(seed).map(_.bytes), Right(k0.bytes)))
      .and(
        expect.same(
          Right(true),
          honest.sign(honest.generate(seed).fixture, message).flatMap(honest.verify(kes.verifyingKey(k0), 0, message, _))
        )
      )
  }

  pureTest("a product key's generation is its super leaf's refusal (it certifies the first sub tree)") {
    expect.same(refused, KesProduct.withLeaf[Blake2b256](1, 1, zeroLeaf).fixture.generate(seed))
  }

  pureTest("a product's signature, and its evolution into a new sub tree, are the leaf's refusal") {
    val honest = KesProduct[Blake2b256](1, 1).fixture
    val kes = KesProduct.withLeaf[Blake2b256](1, 1, zeroLeaf).fixture
    val k0 = honest.generate(seed).fixture
    val k1 = honest.evolve(k0).fixture
    val zeroAt0 = kes.load(k0.bytes, 0).fixture
    val zeroAt1 = kes.load(k1.bytes, 1).fixture
    expect
      .same(refused, kes.sign(zeroAt0, message))
      // within the sub tree nothing is signed: the evolved key is the honest one
      .and(expect.same(Right(k1.bytes), kes.evolve(zeroAt0).map(_.bytes)))
      // the last sub period evolves into a new sub tree, certified by the next super leaf
      .and(expect.same(refused, kes.evolve(zeroAt1)))
      .and(expect.same(refused, kes.evolveTo(zeroAt0, 2)))
      .and(expect.same(Right(2L), honest.evolve(k1).map(_.period)))
  }

  pureTest("Cardano's sum signature is the leaf's refusal; generating and evolving sign nothing") {
    val honest = CardanoSumKes(2).fixture
    val kes = CardanoSumKes.withLeaf(2, zeroLeaf).fixture
    val k0 = kes.generate(seed).fixture
    expect
      .same(refused, kes.sign(k0, message))
      .and(expect.same(refused, kes.evolve(k0).flatMap(kes.sign(_, message))))
      .and(expect.same(honest.generate(seed).map(_.bytes), Right(k0.bytes)))
      .and(expect(honest.sign(honest.generate(seed).fixture, message).isRight, "the honest leaf signs"))
  }
}
