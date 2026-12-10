package xyz.kd5ujc.crypto.signing

import java.nio.charset.StandardCharsets.US_ASCII

import cats.Functor
import cats.effect.std.SecureRandom
import cats.syntax.all._

import xyz.kd5ujc.crypto.signing.CryptoError.{DecodeFailure, EncodingReason, KeyReason, Scheme, Subject}

import cafe.cryptography.curve25519.{CompressedRistretto, Constants, RistrettoElement, Scalar}
import org.bouncycastle.crypto.digests.SHA512Digest
import scodec.bits.ByteVector

/**
 * Schnorr signatures over ristretto255 that verify under the FROST(ristretto255, SHA-512) rule (RFC 9591), so a threshold
 * group signature verifies too. The signer is dilf4s's own hedged-nonce construction (`signing.md` 1.5), not FROST's.
 *
 *   - secret key: a canonical, non-zero scalar; verifying key `PK = [sk]G` (32-byte compressed ristretto255)
 *   - nonce: hedged, `k = Hn(random(32) || sk || msg)` with its own label (`signing.md` 1.5), so repeating the
 *     randomness for another message no longer forces a repeated nonce; signing is randomised
 *   - challenge: `c = H2(R || PK || msg)`; signature `R || z` with `z = k + c sk`
 *   - verification: `[z]G == R + [c]PK`, rejecting identity elements and non-canonical encodings
 *
 * Secret-scalar work runs on elisabeth's constant-time generator table and scalar arithmetic.
 */
sealed trait Ristretto255Schnorr

object Ristretto255Schnorr {

  val RandomnessLength: Int = 32
  private val contextString = "FROST-RISTRETTO255-SHA512-v1"

  /** SHA-512 of `bytes`: the hash the nonce and the challenge are taken from. */
  private def sha512(bytes: ByteVector): Array[Byte] = {
    val d = new SHA512Digest()
    val out = new Array[Byte](64)
    d.update(bytes.toArray, 0, bytes.size.toInt)
    d.doFinal(out, 0)
    out
  }

  /** `hash(contextString || label || parts) mod L`. */
  private def hashToScalarWith(hash: ByteVector => Array[Byte])(label: String, parts: ByteVector*): Scalar =
    Scalar.fromBytesModOrderWide(hash((ByteVector(s"$contextString$label".getBytes(US_ASCII)) +: parts).foldLeft(ByteVector.empty)(_ ++ _)))

  private def hashToScalar(label: String, parts: ByteVector*): Scalar = hashToScalarWith(sha512)(label, parts*)

  private def canonicalScalar(b: ByteVector): Either[DecodeFailure, Scalar] =
    Either.catchNonFatal(Scalar.fromCanonicalBytes(b.toArray)).leftMap(DecodeFailure.Foreign(_))

  /** RFC 9591 `DeserializeElement`: canonical encoding of a non-identity element. */
  private def element(b: ByteVector): Either[DecodeFailure, RistrettoElement] =
    Either
      .catchNonFatal(new CompressedRistretto(b.toArray).decompress())
      .leftMap(DecodeFailure.Foreign(_))
      .filterOrElse(e => !e.ctEquals(RistrettoElement.IDENTITY).equals(1), DecodeFailure.Identity)

  implicit val codec: SchemeCodec[Ristretto255Schnorr] = new SchemeCodec[Ristretto255Schnorr] {
    val name: String = "ristretto255-Schnorr"
    def signingKey(bytes: ByteVector): Either[CryptoError, SigningKey[Ristretto255Schnorr]] =
      SchemeCodec
        .sized(Subject.SigningKey(Scheme.Ristretto255), 32, bytes)
        .flatMap(b =>
          canonicalScalar(b)
            .filterOrElse(s => !s.equals(Scalar.ZERO), DecodeFailure.ZeroScalar)
            .leftMap(e => CryptoError.InvalidKey(KeyReason.ScalarDecode(Scheme.Ristretto255, e)))
            .as(new SigningKey[Ristretto255Schnorr](b))
        )
    def verifyingKeyWidth(bytes: ByteVector): Either[CryptoError, Unit] =
      SchemeCodec.sized(Subject.VerifyingKey(Scheme.Ristretto255), 32, bytes).void
    def signatureWidth(bytes: ByteVector): Either[CryptoError, Unit] =
      Either.cond(
        bytes.size == 64L,
        (),
        CryptoError.InvalidEncoding(Subject.Signature(Scheme.Ristretto255), EncodingReason.RistrettoLength(bytes.size))
      )
    def verifyingKey(bytes: ByteVector): Either[CryptoError, VerifyingKey[Ristretto255Schnorr]] =
      verifyingKeyWidth(bytes).flatMap(_ =>
        element(bytes).bimap(
          e => CryptoError.InvalidKey(KeyReason.Decode(Scheme.Ristretto255, e)),
          _ => VerifyingKey(bytes)
        )
      )
    def signature(bytes: ByteVector): Either[CryptoError, Signature[Ristretto255Schnorr]] =
      for {
        _ <- signatureWidth(bytes)
        _ <- element(bytes.take(32)).leftMap(e =>
          CryptoError.InvalidEncoding(Subject.Signature(Scheme.Ristretto255), EncodingReason.RistrettoElement(e))
        )
        _ <- canonicalScalar(bytes.drop(32)).leftMap(e =>
          CryptoError.InvalidEncoding(Subject.Signature(Scheme.Ristretto255), EncodingReason.RistrettoScalar(e))
        )
      } yield Signature[Ristretto255Schnorr](bytes)
  }

  private def secret(key: SigningKey[Ristretto255Schnorr]): Scalar = Scalar.fromBytesModOrder(key.bytes.toArray)

  implicit val publicKeyOf: PublicKeyOf[Ristretto255Schnorr] = (key: SigningKey[Ristretto255Schnorr]) =>
    VerifyingKey(ByteVector.view(Constants.RISTRETTO_GENERATOR_TABLE.multiply(secret(key)).compress().toByteArray))

  /**
   * The signature with nonce `k = Hn(randomness || sk || message)`, whose hash is `nonceHash` (SHA-512 in every signer;
   * a test's seam). A nonce of zero is refused before anything is multiplied ([[CryptoError.zeroNonce]]): its signature,
   * the identity as `R` and the challenge times the secret scalar as `z`, would give the key away (and this scheme's
   * own decoder refuses that `R`).
   */
  private[crypto] def signWith(nonceHash: ByteVector => Array[Byte])(
    key:        SigningKey[Ristretto255Schnorr],
    message:    ByteVector,
    randomness: ByteVector
  ): Either[CryptoError.InvalidKey, Signature[Ristretto255Schnorr]] = {
    // one copy of the key and one of the message, each read by both hashes (the key also for the public key and the
    // response): a ByteVector may view an array its caller still writes, and one signature must use one key and message
    val sk = key.bytes.toArray
    val x = Scalar.fromBytesModOrder(sk)
    val m = ByteVector.view(message.toArray)
    val k = hashToScalarWith(nonceHash)("hedged-nonce-v1", randomness, ByteVector.view(sk), m)
    Either.cond(
      !k.equals(Scalar.ZERO), {
        val r = ByteVector.view(Constants.RISTRETTO_GENERATOR_TABLE.multiply(k).compress().toByteArray)
        val a = ByteVector.view(Constants.RISTRETTO_GENERATOR_TABLE.multiply(x).compress().toByteArray)
        val c = hashToScalar("chal", r, a, m)
        Signature[Ristretto255Schnorr](r ++ ByteVector.view(c.multiplyAndAdd(x, k).toByteArray))
      },
      CryptoError.zeroNonce
    )
  }

  /**
   * Signing with caller-supplied nonce randomness (32 bytes): pure, for known-answer tests and external RNGs. Randomness
   * of another length is `InvalidEncoding`; a nonce of zero, which no input is known to reach, is refused
   * ([[CryptoError.KeyReason.ZeroNonce]]).
   */
  def signWithRandomness(
    key:        SigningKey[Ristretto255Schnorr],
    message:    ByteVector,
    randomness: ByteVector
  ): Either[CryptoError, Signature[Ristretto255Schnorr]] =
    Either
      .cond(
        randomness.size == RandomnessLength.toLong,
        randomness,
        CryptoError.InvalidEncoding(Subject.NonceRandomness, EncodingReason.Length(RandomnessLength.toLong, randomness.size))
      )
      .flatMap(signWith(sha512)(key, message, _))

  /** Signing with fresh nonce randomness; a nonce of zero is refused as by [[signWithRandomness]]. */
  def signer[F[_]: Functor](implicit R: SecureRandom[F]): RandomizedSigner[F, Ristretto255Schnorr] =
    (key: SigningKey[Ristretto255Schnorr], message: ByteVector) =>
      R.nextBytes(RandomnessLength).map(rand => signWith(sha512)(key, message, ByteVector.view(rand)).leftWiden[CryptoError])

  implicit val verifier: Verifier[Ristretto255Schnorr] =
    (key: VerifyingKey[Ristretto255Schnorr], message: ByteVector, signature: Signature[Ristretto255Schnorr]) =>
      signature.bytes.size == 64L && (for {
        pk <- element(key.bytes)
        r  <- element(signature.bytes.take(32))
        z  <- canonicalScalar(signature.bytes.drop(32))
        c = hashToScalar("chal", signature.bytes.take(32), key.bytes, message)
      } yield Constants.RISTRETTO_GENERATOR_TABLE.multiply(z).ctEquals(r.add(pk.multiply(c))).equals(1)).getOrElse(false)

  /** Seed (32 bytes) -> secret scalar: `SHA-512(seed) mod L`, rejecting the (negligible) zero scalar. */
  implicit val seedDerivation: SeedDerivation[Ristretto255Schnorr] = new SeedDerivation[Ristretto255Schnorr] {
    val seedLength: Long = 32
    def fromSeed(seed: ByteVector): Either[CryptoError, KeyPair[Ristretto255Schnorr]] = {
      val d = new SHA512Digest()
      val out = new Array[Byte](64)
      d.update(seed.toArray, 0, seed.size.toInt)
      d.doFinal(out, 0)
      Either
        .cond(
          seed.size == seedLength,
          seed,
          CryptoError.InvalidEncoding(Subject.RistrettoSeed, EncodingReason.Length(seedLength, seed.size))
        )
        .flatMap(_ => codec.signingKey(ByteVector.view(Scalar.fromBytesModOrderWide(out).toByteArray)))
        .map(sk => KeyPair(sk, publicKeyOf.verifyingKey(sk)))
    }
  }
}
