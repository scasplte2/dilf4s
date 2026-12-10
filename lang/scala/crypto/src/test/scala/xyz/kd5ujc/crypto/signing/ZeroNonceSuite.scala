package xyz.kd5ujc.crypto.signing

import java.nio.charset.StandardCharsets.US_ASCII

import xyz.kd5ujc.crypto.keys.{Ed25519Bip32, Secret}
import xyz.kd5ujc.test.fixture

import org.bouncycastle.math.ec.rfc8032.{Ed25519 => Rfc8032}
import org.scalacheck.Gen
import scodec.bits.{ByteVector, hex}
import weaver.SimpleIOSuite
import weaver.scalacheck.Checkers

/**
 * A nonce of zero is refused, as `InvalidKey` of reason `ZeroNonce`, before anything is multiplied: by Ed25519's expanded
 * signer (Ed25519, Ed25519-BIP32 and the KES leaves) and by ristretto255's. No input is known to reach it, so the nonce's
 * hash is replaced through the signers' seam with one that gives zero for exactly the nonce's input.
 */
object ZeroNonceSuite extends SimpleIOSuite with Checkers {

  private val refused: Either[CryptoError, Nothing] = Left(new CryptoError.InvalidKey(CryptoError.KeyReason.ZeroNonce))
  private val seed: ByteVector = ByteVector.fill(32)(0x5a)
  private val message: ByteVector = hex"7a65726f2d6e6f6e6365"
  private val other: ByteVector = hex"6f74686572"

  /** L, the group order shared by edwards25519 and ristretto255, little-endian in 32 bytes. */
  private val l: ByteVector = hex"edd3f55c1a631258d69cf7a2def9de1400000000000000000000000000000010"

  /** The encoding of the basepoint, `[1]B`. */
  private val basepoint: ByteVector = hex"5866666666666666666666666666666666666666666666666666666666666666"

  /** SHA-512, except that the nonce input `target` hashes to `wide`, the 64 little-endian bytes reduced mod L. */
  private def nonceAt(target: ByteVector, wide: ByteVector): ByteVector => Array[Byte] =
    in => if (in == target) wide.toArray else Ed25519.sha512(in)

  private val zero: ByteVector = ByteVector.low(64)
  private val order: ByteVector = l ++ ByteVector.low(32)
  private val orderPlusOne: ByteVector = l.update(0, (l(0) + 1).toByte) ++ ByteVector.low(32)

  private val bytes: Gen[ByteVector] = Gen.listOf(Gen.choose(Byte.MinValue, Byte.MaxValue)).map(ByteVector(_))
  private val seed32: Gen[ByteVector] = Gen.listOfN(32, Gen.choose(Byte.MinValue, Byte.MaxValue)).map(ByteVector(_))
  implicit private val showPair: cats.Show[(ByteVector, ByteVector)] = cats.Show.show { case (a, b) => s"${a.toHex}/${b.toHex}" }

  test("Ed25519 signs as BouncyCastle's RFC 8032 signer did, byte for byte") {
    forall(Gen.zip(seed32, bytes)) {
      case (s, m) =>
        val expected = new Array[Byte](Rfc8032.SIGNATURE_SIZE)
        Rfc8032.sign(s.toArray, 0, m.toArray, 0, m.size.toInt, expected, 0)
        expect.same(Right(ByteVector.view(expected)), Ed25519.signer.sign(new SigningKey[Ed25519](s), m).map(_.bytes))
    }
  }

  pureTest("Ed25519: a nonce of zero is refused as InvalidKey(ZeroNonce), and only that nonce") {
    val (_, prefix) = Ed25519.expand(seed)
    val seam = nonceAt(prefix ++ message, zero)
    expect
      .same(refused, Ed25519.signSeed(seam)(seed, message))
      .and(expect.same(Left(CryptoError.zeroNonce), Ed25519.signSeed(seam)(seed, message)))
      .and(expect.same(Ed25519.signer.sign(new SigningKey[Ed25519](seed), other).map(_.bytes), Ed25519.signSeed(seam)(seed, other)))
  }

  pureTest("Ed25519: the nonce is checked after its reduction mod L (L is refused, L + 1 signs with R = B and verifies)") {
    val kp = Ed25519.seedDerivation.fromSeed(seed).fixture
    val (_, prefix) = Ed25519.expand(seed)
    val atL = Ed25519.signSeed(nonceAt(prefix ++ message, order))(seed, message)
    val atLPlusOne = Ed25519.signSeed(nonceAt(prefix ++ message, orderPlusOne))(seed, message)
    expect
      .same(refused, atL)
      .and(expect.same(Right(basepoint), atLPlusOne.map(_.take(32))))
      .and(expect(atLPlusOne.exists(sig => Ed25519.verifier.verify(kp.verifying, message, Signature[Ed25519](sig))), "it verifies"))
  }

  pureTest("Ed25519-BIP32: a nonce of zero is refused as InvalidKey(ZeroNonce), the nonce prefix being kR") {
    val key = Ed25519Bip32.icarus(Secret(seed.take(16))).fixture.key
    val seam = nonceAt(key.bytes.drop(32) ++ message, zero)
    expect
      .same(refused, Ed25519Bip32.signWith(seam)(key, message))
      .and(expect.same(refused, Ed25519Bip32.signWith(nonceAt(key.bytes.drop(32) ++ message, order))(key, message)))
      .and(expect.same(Ed25519Bip32.signer.sign(key, other), Ed25519Bip32.signWith(seam)(key, other)))
      .and(expect.same(Ed25519Bip32.signer.sign(key, message), Ed25519Bip32.signWith(Ed25519.sha512)(key, message)))
  }

  pureTest("ristretto255: a hedged nonce of zero is refused as InvalidKey(ZeroNonce), and only that nonce") {
    val key = Ristretto255Schnorr.seedDerivation.fromSeed(seed).fixture.signing
    val randomness = ByteVector.fill(32)(0x42)
    val input = ByteVector("FROST-RISTRETTO255-SHA512-v1hedged-nonce-v1".getBytes(US_ASCII)) ++ randomness ++ key.bytes ++ message
    val seam = nonceAt(input, zero)
    expect
      .same(refused, Ristretto255Schnorr.signWith(seam)(key, message, randomness))
      .and(expect.same(refused, Ristretto255Schnorr.signWith(nonceAt(input, order))(key, message, randomness)))
      .and(
        expect
          .same(Ristretto255Schnorr.signWithRandomness(key, other, randomness), Ristretto255Schnorr.signWith(seam)(key, other, randomness))
      )
      .and(
        expect.same(
          Ristretto255Schnorr.signWithRandomness(key, message, randomness),
          Ristretto255Schnorr.signWith(Ed25519.sha512)(key, message, randomness)
        )
      )
  }

  /**
   * A message whose array its caller writes while the signer runs (a `ByteVector.view`): the nonce's hash writes it,
   * as another thread could between the nonce's read and the challenge's, and returns SHA-512 of what it was given.
   */
  private def writtenDuring(
    sign: (ByteVector => Array[Byte], ByteVector) => Either[CryptoError, ByteVector]
  ): Either[CryptoError, ByteVector] = {
    val backing = message.toArray
    sign(
      in => {
        backing(0) = (backing(0) ^ 0xff).toByte
        Ed25519.sha512(in)
      },
      ByteVector.view(backing)
    )
  }

  pureTest(
    "Ed25519 and ristretto255 sign one copy of the message: a write to its array between the nonce and the challenge changes nothing"
  ) {
    val key = Ristretto255Schnorr.seedDerivation.fromSeed(seed).fixture.signing
    val randomness = ByteVector.fill(32)(0x42)
    expect
      .same(
        Ed25519.signer.sign(new SigningKey[Ed25519](seed), message).map(_.bytes),
        writtenDuring((hash, m) => Ed25519.signSeed(hash)(seed, m))
      )
      .and(
        expect.same(
          Ristretto255Schnorr.signWithRandomness(key, message, randomness).map(_.bytes),
          writtenDuring((hash, m) => Ristretto255Schnorr.signWith(hash)(key, m, randomness).map(_.bytes))
        )
      )
  }

  pureTest(
    "Ed25519-BIP32 and ristretto255 sign with one copy of the key: a write to its array between the nonce and the challenge changes nothing"
  ) {
    // a key decoded from a view of an array its caller keeps, which the nonce's hash writes (as another thread could)
    def keyWrittenDuring[K](original: ByteVector, decode: ByteVector => K)(
      sign: (ByteVector => Array[Byte], K) => Either[CryptoError, ByteVector]
    ) = {
      val backing = original.toArray
      val key = decode(ByteVector.view(backing))
      sign(
        in => {
          backing(5) = (backing(5) ^ 0xff).toByte
          Ed25519.sha512(in)
        },
        key
      )
    }
    val expanded = ByteVector.view(Ed25519.sha512(ByteVector.view("an Ed25519-BIP32 key".getBytes(US_ASCII))))
    val bip32 = expanded.update(0, (expanded(0) & 0xf8).toByte).update(31, (expanded(31) & 0x7f).toByte)
    val ristretto = Ristretto255Schnorr.seedDerivation.fromSeed(seed).fixture.signing.bytes
    val randomness = ByteVector.fill(32)(0x42)
    expect
      .same(
        Ed25519Bip32.signer.sign(Ed25519Bip32.codec.signingKey(bip32).fixture, message).map(_.bytes),
        keyWrittenDuring(bip32, Ed25519Bip32.codec.signingKey(_).fixture)((hash, k) => Ed25519Bip32.signWith(hash)(k, message).map(_.bytes))
      )
      .and(
        expect.same(
          Ristretto255Schnorr.signWithRandomness(Ristretto255Schnorr.codec.signingKey(ristretto).fixture, message, randomness).map(_.bytes),
          keyWrittenDuring(ristretto, Ristretto255Schnorr.codec.signingKey(_).fixture)((hash, k) =>
            Ristretto255Schnorr.signWith(hash)(k, message, randomness).map(_.bytes)
          )
        )
      )
  }
}
