package xyz.kd5ujc.crypto.signing

import java.security.MessageDigest

import cats.syntax.all._
import cats.{Eq, Show}

import xyz.kd5ujc.crypto.signing.CryptoError.{EncodingReason, KeyReason, Scheme, Subject}

import scodec.bits.ByteVector

/**
 * A secret signing key for scheme `S`. Its bytes never appear in `toString`, and equality is constant-time. Built only
 * through the scheme's [[SchemeCodec]] or key derivation.
 */
final class SigningKey[S] private[crypto] (val bytes: ByteVector) {
  override def toString: String = "SigningKey(<redacted>)"
  override def equals(other: Any): Boolean = other match {
    case that: SigningKey[_] => MessageDigest.isEqual(bytes.toArray, that.bytes.toArray)
    case _                   => false
  }
  override def hashCode: Int = bytes.size.toInt
}

final case class VerifyingKey[S] private[crypto] (bytes: ByteVector)
final case class Signature[S] private[crypto] (bytes: ByteVector)
final case class KeyPair[S](signing: SigningKey[S], verifying: VerifyingKey[S])

object VerifyingKey {
  implicit def show[S]: Show[VerifyingKey[S]] = Show.show(k => s"VerifyingKey(${k.bytes.toHex})")
  implicit def eq[S]: Eq[VerifyingKey[S]] = Eq.fromUniversalEquals
}

object Signature {
  implicit def show[S]: Show[Signature[S]] = Show.show(s => s"Signature(${s.bytes.toHex})")
  implicit def eq[S]: Eq[Signature[S]] = Eq.fromUniversalEquals
}

/** Validating decoders for a scheme's keys and signatures (lengths, and curve membership where checkable). */
trait SchemeCodec[S] {
  def name: String
  def signingKey(bytes:   ByteVector): Either[CryptoError, SigningKey[S]]
  def verifyingKey(bytes: ByteVector): Either[CryptoError, VerifyingKey[S]]
  def signature(bytes:    ByteVector): Either[CryptoError, Signature[S]]

  /** A verifying key's width alone, none of its bytes read: the refusal `verifyingKey` gives first. */
  def verifyingKeyWidth(bytes: ByteVector): Either[CryptoError, Unit]

  /** A signature's width alone, none of its bytes read: the refusal `signature` gives first. */
  def signatureWidth(bytes: ByteVector): Either[CryptoError, Unit]
}

object SchemeCodec {

  def apply[S](implicit C: SchemeCodec[S]): SchemeCodec[S] = C

  /** Exactly `expected` bytes, or `InvalidEncoding`: a wrong length is malformed, never an invalid key. */
  def sized(what: Subject, expected: Long, bytes: ByteVector): Either[CryptoError, ByteVector] =
    Either.cond(bytes.size == expected, bytes, CryptoError.InvalidEncoding(what, EncodingReason.Length(expected, bytes.size)))

  /**
   * Verification over raw encodings. A call with several faults is refused for the first in `conformance.md` section
   * 5's order: the key's, the message's (`message`, where the scheme fixes its width) and the signature's widths, in
   * argument order, then the key's rules (its point), then the signature's. A decoded pair then verifies or not.
   */
  def verifyBytes[S, M](codec: SchemeCodec[S], message: ByteVector => Either[CryptoError, M])(
    verify: (VerifyingKey[S], M, Signature[S]) => Boolean
  )(key: ByteVector, msg: ByteVector, signature: ByteVector): Either[CryptoError, Boolean] =
    for {
      m <- measure(codec, message)(key, msg, signature)
      k <- codec.verifyingKey(key)
      s <- codec.signature(signature)
    } yield verify(k, m, s)

  /**
   * The refusals [[verifyBytes]] gives first: the key's, the message's and the signature's widths, in argument order,
   * only their sizes read, giving the message as the scheme reads it. A caller that copies its arguments measures views
   * of them first, so a malformed call copies nothing.
   */
  def measure[S, M](codec: SchemeCodec[S], message: ByteVector => Either[CryptoError, M])(
    key:       ByteVector,
    msg:       ByteVector,
    signature: ByteVector
  ): Either[CryptoError, M] =
    for {
      _ <- codec.verifyingKeyWidth(key)
      m <- message(msg)
      _ <- codec.signatureWidth(signature)
    } yield m

  /** [[measure]] for a scheme whose messages have any length. */
  def measureAny[S](codec: SchemeCodec[S])(key: ByteVector, message: ByteVector, signature: ByteVector): Either[CryptoError, Unit] =
    measure[S, ByteVector](codec, Right(_))(key, message, signature).void

  /** [[verifyBytes]] for a scheme whose messages have any length. */
  def verifyAnyBytes[S](codec: SchemeCodec[S], verifier: Verifier[S])(
    key:       ByteVector,
    message:   ByteVector,
    signature: ByteVector
  ): Either[CryptoError, Boolean] =
    verifyBytes[S, ByteVector](codec, Right(_))(verifier.verify)(key, message, signature)

  /** A SEC1 compressed tag (02 or 03) leads `b`; SEC1 parsers also take other tags (00, 04, 06, 07) at other lengths. */
  def compressedTag(b: ByteVector): Boolean = b.headOption.exists(t => t == 0x02 || t == 0x03)

  /** Fixed-length codec with optional extra validation of verifying keys. */
  def fixed[S](
    scheme:    Scheme,
    skLength:  Long,
    vkLength:  Long,
    sigLength: Long,
    validVk:   ByteVector => Boolean = _ => true
  ): SchemeCodec[S] =
    new SchemeCodec[S] {
      val name: String = scheme.label
      private def length(what: Subject, expected: Long, b: ByteVector): Either[CryptoError, ByteVector] =
        sized(what, expected, b)
      def signingKey(bytes: ByteVector): Either[CryptoError, SigningKey[S]] =
        length(Subject.SigningKey(scheme), skLength, bytes).map(new SigningKey[S](_))
      def verifyingKeyWidth(bytes: ByteVector): Either[CryptoError, Unit] = length(Subject.VerifyingKey(scheme), vkLength, bytes).void
      def signatureWidth(bytes:    ByteVector): Either[CryptoError, Unit] = length(Subject.Signature(scheme), sigLength, bytes).void
      def verifyingKey(bytes: ByteVector): Either[CryptoError, VerifyingKey[S]] =
        verifyingKeyWidth(bytes)
          .flatMap(_ => Either.cond(validVk(bytes), VerifyingKey[S](bytes), CryptoError.InvalidKey(KeyReason.InvalidPoint(scheme))))
      def signature(bytes: ByteVector): Either[CryptoError, Signature[S]] =
        signatureWidth(bytes).as(Signature[S](bytes))
    }
}
