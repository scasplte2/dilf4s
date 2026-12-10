package xyz.kd5ujc.crypto.signing

import cats.syntax.all._

import xyz.kd5ujc.crypto.curve25519.Point
import xyz.kd5ujc.crypto.signing.CryptoError.Scheme

import cafe.cryptography.curve25519.{Constants, Scalar}
import org.bouncycastle.crypto.digests.SHA512Digest
import org.bouncycastle.math.ec.rfc8032.{Ed25519 => Rfc8032}
import scodec.bits.ByteVector

/**
 * Ed25519 (pure, deterministic). Key derivation uses BouncyCastle's constant-time RFC 8032 implementation. Signing does
 * not: BouncyCastle's signer computes its nonce internally, and the nonce must be seen to refuse a zero one
 * ([[CryptoError.KeyReason.ZeroNonce]]), whose signature would give the key away. Signing is RFC 8032 section 5.1.6 on
 * curve25519-elisabeth's constant-time basepoint table and scalar arithmetic ([[Ed25519.signExpanded]], which
 * Ed25519-BIP32 and the KES leaves share), byte for byte BouncyCastle's signature for every other nonce. Each call
 * allocates its own buffers, which never escape.
 *
 * **Verification follows ZIP-215** (the default [[Ed25519.verifier]]): `A` and `R` may be non-canonical encodings but
 * must decode to curve points, `S` must be canonical, and the check is cofactored, `[8]([S]B - R - [k]A) = 0`. ZIP-215
 * fully specifies validity, so every implementation agrees on every signature (consensus-safe, batch-compatible).
 * [[Ed25519.strictVerifier]] is RFC 8032 section 5.1.7 made exact: ZIP-215's check, plus canonical encodings of `A`
 * and `R`, neither of small order.
 */
sealed trait Ed25519

object Ed25519 {

  val SeedLength: Long = 32
  val KeyLength: Long = 32
  val SignatureLength: Long = 64

  /** Verifying keys must decode to a curve point under ZIP-215 rules (non-canonical encodings allowed). */
  implicit val codec: SchemeCodec[Ed25519] =
    SchemeCodec.fixed[Ed25519](Scheme.Ed25519, KeyLength, KeyLength, SignatureLength, vk => Zip215.decode(vk).isDefined)

  implicit val publicKeyOf: PublicKeyOf[Ed25519] = (key: SigningKey[Ed25519]) => {
    val pk = new Array[Byte](Rfc8032.PUBLIC_KEY_SIZE)
    Rfc8032.generatePublicKey(key.bytes.toArray, 0, pk, 0)
    VerifyingKey[Ed25519](ByteVector.view(pk))
  }

  implicit val signer: Signer[Ed25519] = (key: SigningKey[Ed25519], message: ByteVector) =>
    signSeed(sha512)(key.bytes, message).map(Signature[Ed25519](_))

  /** SHA-512 of `bytes`: the hash RFC 8032 takes its expanded key, nonce and challenge from. */
  private[crypto] def sha512(bytes: ByteVector): Array[Byte] = {
    val d = new SHA512Digest()
    val in = bytes.toArray
    val out = new Array[Byte](64)
    d.update(in, 0, in.length)
    d.doFinal(out, 0)
    out
  }

  /**
   * The RFC 8032 expansion of a 32-byte seed: the clamped secret scalar (reduced mod L, which `[s]B` cannot tell
   * apart) and the nonce prefix, the halves of `SHA-512(seed)`.
   */
  private[crypto] def expand(seed: ByteVector): (Scalar, ByteVector) = {
    val h = ByteVector.view(sha512(seed))
    val lo = h.take(32)
    val clamped = lo.update(0, (lo(0) & 0xf8).toByte).update(31, ((lo(31) & 0x7f) | 0x40).toByte)
    (Scalar.fromBytesModOrder(clamped.toArray), h.drop(32))
  }

  /**
   * The Ed25519 signature of `message` by a 32-byte `seed`: its expansion, signed by [[signExpanded]], whose nonce hash
   * is `nonceHash` (SHA-512 in every signer; a test's seam).
   */
  private[crypto] def signSeed(nonceHash: ByteVector => Array[Byte])(
    seed:    ByteVector,
    message: ByteVector
  ): Either[CryptoError.InvalidKey, ByteVector] = {
    val (s, prefix) = expand(seed)
    signExpanded(nonceHash)(s, prefix, ByteVector.view(Constants.ED25519_BASEPOINT_TABLE.multiply(s).compress().toByteArray), message)
  }

  /**
   * RFC 8032 signing (section 5.1.6) with an expanded key, the secret scalar `s`, the nonce `prefix` and the public key
   * `a` (computed only once the nonce has passed): `r = SHA-512(prefix || M) mod L`, `R = [r]B`,
   * `S = r + SHA-512(R || A || M) s mod L`. A nonce of zero is refused before anything is multiplied
   * ([[CryptoError.zeroNonce]]): its signature, the identity as `R` and the challenge times `s` as `S`, would give the
   * key away. The nonce's hash is `nonceHash` (SHA-512 in every signer; a test's seam); the challenge's is always
   * SHA-512.
   */
  private[crypto] def signExpanded(nonceHash: ByteVector => Array[Byte])(
    s:       Scalar,
    prefix:  ByteVector,
    a:       => ByteVector,
    message: ByteVector
  ): Either[CryptoError.InvalidKey, ByteVector] = {
    // one copy, read by both hashes: a ByteVector may view an array its caller still writes
    val m = ByteVector.view(message.toArray)
    val r = Scalar.fromBytesModOrderWide(nonceHash(prefix ++ m))
    Either.cond(
      !r.equals(Scalar.ZERO), {
        val rPoint = ByteVector.view(Constants.ED25519_BASEPOINT_TABLE.multiply(r).compress().toByteArray)
        val k = Scalar.fromBytesModOrderWide(sha512(rPoint ++ a ++ m))
        rPoint ++ ByteVector.view(k.multiplyAndAdd(s, r).toByteArray)
      },
      CryptoError.zeroNonce
    )
  }

  /** ZIP-215 verification (the consensus rule). */
  implicit val verifier: Verifier[Ed25519] = (key: VerifyingKey[Ed25519], message: ByteVector, signature: Signature[Ed25519]) =>
    Zip215.verify(key.bytes, message, signature.bytes)

  /**
   * Strict verification (RFC 8032 section 5.1.7): canonical `S`; `A` and `R` canonical encodings (`y < p`, and no sign
   * bit on `x = 0`), neither of small order; and the cofactored check `[8]([S]B - R - [k]A) = 0`. It accepts a subset
   * of what ZIP-215 accepts.
   */
  val strictVerifier: Verifier[Ed25519] = (key: VerifyingKey[Ed25519], message: ByteVector, signature: Signature[Ed25519]) =>
    Zip215.verifyStrict(key.bytes, message, signature.bytes)

  /**
   * libsodium's `crypto_sign_ed25519_verify_detached` (as used by Cardano, e.g. for KES leaves): canonical `S`;
   * a canonical-`y`, non-small-order `A`; and the **cofactorless** check that `[S]B - [k]A` encodes exactly to `R` and
   * is not of small order. Stricter than ZIP-215; use it only where libsodium compatibility is the rule.
   */
  val libsodiumVerifier: Verifier[Ed25519] = (key: VerifyingKey[Ed25519], message: ByteVector, signature: Signature[Ed25519]) =>
    Zip215.verifyLibsodium(key.bytes, message, signature.bytes)

  /** The RFC 8032 secret key is the 32-byte seed itself. */
  implicit val seedDerivation: SeedDerivation[Ed25519] = new SeedDerivation[Ed25519] {
    val seedLength: Long = SeedLength
    def fromSeed(seed: ByteVector): Either[CryptoError, KeyPair[Ed25519]] =
      codec.signingKey(seed).map(sk => KeyPair(sk, publicKeyOf.verifyingKey(sk)))
  }

  /**
   * ZIP-215 decoding and the cofactored verification equation, on the variable-time edwards25519 core
   * ([[xyz.kd5ujc.crypto.curve25519.Point]]): it touches only public data.
   */
  private[signing] object Zip215 {

    /** Decompression accepting non-canonical `y` (and `-0`), rejecting non-curve encodings. */
    def decode(bytes: ByteVector): Option[Point] = Point.decode(bytes)

    private def canonicalScalar(bytes: ByteVector): Option[Scalar] =
      Either.catchNonFatal(Scalar.fromCanonicalBytes(bytes.toArray)).toOption

    private val p: BigInt = BigInt(2).pow(255) - 19
    private def canonicalY(b: ByteVector): Boolean = BigInt(1, b.update(31, (b(31) & 0x7f).toByte).reverse.toArray) < p

    /** `k = SHA-512(R || A || M) mod L`. */
    private def challenge(signature: ByteVector, key: ByteVector, message: ByteVector): Scalar =
      Scalar.fromBytesModOrderWide(sha512(signature.take(32) ++ key ++ message))

    def verifyLibsodium(key: ByteVector, message: ByteVector, signature: ByteVector): Boolean =
      signature.size == SignatureLength && key.size == KeyLength && canonicalY(key) && (for {
        a <- decode(key).filterNot(_.isSmallOrder)
        s <- canonicalScalar(signature.drop(32))
        // [S]B - [k]A with k itself (not -k mod L): the check is cofactorless, so the torsion part of A matters
        r = Point.doubleScalarMultiplyBasepoint(challenge(signature, key, message), a.negate, s)
      } yield r.compress == signature.take(32) && !r.isSmallOrder).getOrElse(false)

    def verify(key: ByteVector, message: ByteVector, signature: ByteVector): Boolean =
      signature.size == SignatureLength && key.size == KeyLength && (for {
        a <- decode(key)
        r <- decode(signature.take(32))
        s <- canonicalScalar(signature.drop(32))
        k = challenge(signature, key, message)
      } yield Point.cofactoredEquation(s, k, a, r)).getOrElse(false)

    /** A canonical encoding of a point not of small order: it decodes, re-encodes to itself, and `[8]P` is not `0`. */
    def strictPoint(bytes: ByteVector): Option[Point] =
      decode(bytes).filter(p => p.compress == bytes && !p.isSmallOrder)

    def verifyStrict(key: ByteVector, message: ByteVector, signature: ByteVector): Boolean =
      signature.size == SignatureLength && key.size == KeyLength && (for {
        a <- strictPoint(key)
        r <- strictPoint(signature.take(32))
        s <- canonicalScalar(signature.drop(32))
        k = challenge(signature, key, message)
      } yield Point.cofactoredEquation(s, k, a, r)).getOrElse(false)
  }
}
