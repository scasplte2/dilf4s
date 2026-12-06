package xyz.kd5ujc.crypto.signing

import xyz.kd5ujc.core.canonical.WireProjection
import xyz.kd5ujc.models.crypto_errors.CryptoErrorKind
import xyz.kd5ujc.models.{crypto_errors => wire}

enum CryptoError {
  case InvalidEncoding(subject: CryptoError.Subject, reason: CryptoError.EncodingReason)
  case InvalidKey(reason: CryptoError.KeyReason)
  case BackendFailure(operation: CryptoError.Operation, cause: Throwable)

  def kind: CryptoErrorKind = this match {
    case InvalidEncoding(_, _) => CryptoErrorKind.InvalidEncoding
    case InvalidKey(_)         => CryptoErrorKind.InvalidKey
    case BackendFailure(_, _)  => CryptoErrorKind.BackendFailure
  }

  def message: String = this match {
    case InvalidEncoding(subject, reason) => s"${subject.label}: ${reason.message}"
    case InvalidKey(reason)               => reason.message
    case BackendFailure(operation, cause) => s"${operation.label}: ${CryptoError.describe(cause)}"
  }
}

object CryptoError {

  /**
   * The refusal of a signature whose nonce is zero ([[KeyReason.ZeroNonce]]): one value for every signer that makes
   * it, typed as the `InvalidKey` it is, so a KES leaf's refusal is known to be one.
   */
  val zeroNonce: CryptoError.InvalidKey = new CryptoError.InvalidKey(KeyReason.ZeroNonce)

  private[crypto] def describe(cause: Throwable): String = Option(cause.getMessage).getOrElse(cause.getClass.getName)

  enum Scheme(val label: String, val keyLabel: String) {
    case Ed25519 extends Scheme("Ed25519", "Ed25519")
    case Ed25519Bip32 extends Scheme("Ed25519-BIP32", "Ed25519-BIP32")
    case Secp256k1Ecdsa extends Scheme("secp256k1-ECDSA", "secp256k1")
    case Bip340 extends Scheme("BIP-340", "BIP-340")
    case TaggedSchnorr extends Scheme("secp256k1-tagged-Schnorr", "secp256k1-tagged-Schnorr")
    case P256 extends Scheme("P-256-ECDSA", "P-256")
    case Ristretto255 extends Scheme("ristretto255-Schnorr", "ristretto255")
    case Bls extends Scheme("BLS12-381-PoP", "BLS")
  }

  enum Subject {
    case SigningKey(scheme: Scheme)
    case VerifyingKey(scheme: Scheme)
    case Signature(scheme: Scheme)
    case Bip340Message, Bip340AuxiliaryRandomness, NonceRandomness, RistrettoSeed, BlsAggregate, HashToCurveDst
    case EcrecoverDigest, EcrecoverSignature

    def label: String = this match {
      case SigningKey(Scheme.Secp256k1Ecdsa) => "secp256k1-ECDSA signing key"
      case SigningKey(scheme)                => s"${scheme.keyLabel} signing key"
      case VerifyingKey(Scheme.Bls)          => "BLS public key"
      case VerifyingKey(scheme)              => s"${scheme.keyLabel} verifying key"
      case Signature(scheme)                 => s"${scheme.keyLabel} signature"
      case Bip340Message                     => "BIP-340 message"
      case Bip340AuxiliaryRandomness         => "BIP-340 auxiliary randomness"
      case NonceRandomness                   => "nonce randomness"
      case RistrettoSeed                     => "ristretto255 seed"
      case BlsAggregate                      => "BLS aggregate"
      case HashToCurveDst                    => "hash-to-curve DST"
      case EcrecoverDigest                   => "ecrecover digest"
      case EcrecoverSignature                => "ecrecover signature"
    }
  }

  enum Operation(val label: String) {
    case SecKeyVerify extends Operation("secp256k1 secKeyVerify")
    case PubkeyParse extends Operation("secp256k1 pubkeyParse")
    case Verify extends Operation("secp256k1 verify")
    case PrivKeyTweakAdd extends Operation("secp256k1 privKeyTweakAdd")
    case PubKeyTweakAdd extends Operation("secp256k1 pubKeyTweakAdd")
    case SignSchnorr extends Operation("secp256k1 signSchnorr")
    case VerifySchnorr extends Operation("secp256k1 verifySchnorr")
    case BlsSecret extends Operation("blst from_bendian")
    case BlsG1Decode extends Operation("blst P1_Affine")
    case BlsG2Decode extends Operation("blst P2_Affine")
    case BlsPublicKey extends Operation("blst P1")
    case BlsSign extends Operation("blst sign")
    case BlsVerify extends Operation("blst core_verify")
    case BlsAggregate extends Operation("blst aggregate")
    case BlsPairing extends Operation("blst pairing")
    case BlsHashToCurve extends Operation("blst hash_to")
    case BlsMaster extends Operation("blst derive_master_eip2333")
    case BlsChild extends Operation("blst derive_child_eip2333")

    /** An ECDSA signer's call (libsecp256k1's for secp256k1, BouncyCastle's for P-256). */
    case EcdsaSign extends Operation("ECDSA sign")
  }

  enum DecodeFailure {
    case Foreign(cause: Throwable)
    case Backend(cause: CryptoError.BackendFailure)
    case Identity, ZeroScalar
  }

  enum EncodingReason {
    case Length(expected: Long, actual: Long)

    /** An ECDSA signature's `r` or `s` outside `[1, n)`. */
    case EcdsaScalarRange

    /** An ECDSA signature's `s` above `n/2`. */
    case HighS
    case RistrettoLength(actual: Long)
    case RistrettoElement(cause: DecodeFailure)
    case RistrettoScalar(cause: DecodeFailure)
    case BlsDecode(cause: CryptoError.BackendFailure)
    case OutsideG2, EmptyAggregate, InvalidDst
    case Recovery(cause: Ecrecover.Error)

    def message: String = this match {
      case Length(expected, actual)                                      => s"expected $expected bytes, got $actual"
      case EcdsaScalarRange                                              => "r and s must be in [1, n)"
      case HighS                                                         => "s must be low (s <= n/2)"
      case RistrettoLength(_) | RistrettoElement(_) | RistrettoScalar(_) => "expected R (non-identity element) || z (canonical scalar)"
      case BlsDecode(_)                                                  => "does not decode"
      case OutsideG2                                                     => "outside G2"
      case EmptyAggregate                                                => "at least one signature is required"
      case InvalidDst                                                    => "must be 1..255 printable ASCII characters"
      case Recovery(cause)                                               => cause.message
    }
  }

  enum KeyReason {
    case ScalarRange(scheme: Scheme)
    case InvalidPoint(scheme: Scheme)
    case CompressedPoint(scheme: Scheme)
    case Decode(scheme: Scheme, cause: DecodeFailure)
    case ScalarDecode(scheme: Scheme, cause: DecodeFailure)
    case Ed25519Bip32Scalar

    /** A BLS verifying key outside G1's order-r subgroup (its identity is `Decode(Bls, Identity)`). */
    case BlsSubgroup
    case Eip2333SeedLength(actual: Long)
    case Eip2333Index(actual: Long)

    /**
     * A signature whose nonce, reduced mod the group order, is zero (Ed25519, Ed25519-BIP32 and KES leaves,
     * ristretto255): its `R` is the identity and its `S` the challenge times the secret scalar, which gives the key
     * away, so none is made. No input is known to reach it.
     */
    case ZeroNonce
    case Recovery(cause: Ecrecover.Error)

    def message: String = this match {
      case ScalarRange(Scheme.Bls) => "BLS secret key must be a scalar in [1, r)"
      case ScalarRange(Scheme.Ristretto255) | ScalarDecode(Scheme.Ristretto255, _) =>
        "ristretto255 secret key must be a canonical non-zero scalar"
      case ScalarRange(scheme)                    => s"${scheme.keyLabel} secret key must be a scalar in [1, n)"
      case InvalidPoint(scheme)                   => s"${scheme.keyLabel} verifying key is not a valid point"
      case CompressedPoint(scheme)                => s"${scheme.keyLabel} verifying key is not a compressed point"
      case Decode(scheme, DecodeFailure.Identity) => s"${scheme.keyLabel} verifying key is the identity"
      case Decode(Scheme.Ristretto255, _)         => "ristretto255 verifying key is not a canonical element"
      case Decode(Scheme.Bls, _)                  => "BLS public key does not decode"
      case Decode(scheme, _)                      => s"${scheme.keyLabel} verifying key is not a valid point"
      case ScalarDecode(scheme, _)                => s"${scheme.keyLabel} secret key must be a scalar in [1, n)"
      case Ed25519Bip32Scalar                     => "kL must be a multiple of 8 below 2^255"
      case BlsSubgroup                            => "BLS public key is outside G1"
      case Eip2333SeedLength(_)                   => "EIP-2333 seeds are at least 32 bytes"
      case Eip2333Index(_)                        => "EIP-2333 indices are 32-bit"
      case ZeroNonce                              => "the nonce is zero: its signature would give the secret key away"
      case Recovery(cause)                        => cause.message
    }
  }

  // ------------------------------------------------------------------ wire views (conformance.md section 6)

  /** A scheme as the schema names it. */
  given WireProjection[Scheme, wire.SigningScheme] = {
    case Scheme.Ed25519        => wire.SigningScheme.Ed25519
    case Scheme.Ed25519Bip32   => wire.SigningScheme.Ed25519Bip32
    case Scheme.Secp256k1Ecdsa => wire.SigningScheme.Secp256k1Ecdsa
    case Scheme.Bip340         => wire.SigningScheme.Bip340
    case Scheme.TaggedSchnorr  => wire.SigningScheme.Secp256k1TaggedSchnorr
    case Scheme.P256           => wire.SigningScheme.P256Ecdsa
    case Scheme.Ristretto255   => wire.SigningScheme.Ristretto255Schnorr
    case Scheme.Bls            => wire.SigningScheme.Bls12381Pop
  }

  private def scheme(s: Scheme): wire.SigningScheme = WireProjection[Scheme, wire.SigningScheme].wire(s)

  /** Whether a decoder refused the identity: every other decode failure is a non-point. */
  private def identity(f: DecodeFailure): Boolean = f match {
    case DecodeFailure.Identity                                                         => true
    case DecodeFailure.Foreign(_) | DecodeFailure.Backend(_) | DecodeFailure.ZeroScalar => false
  }

  /**
   * A verifying key that is no point: for BLS, one coarse reason with a point outside G1's subgroup, which blst and noble
   * check while decoding.
   */
  private def notAPoint(s: Scheme): wire.CryptoKeyReason = s match {
    case Scheme.Bls => wire.CryptoKeyReason.NotInGroup(scheme(s))
    case Scheme.Ed25519 | Scheme.Ed25519Bip32 | Scheme.Secp256k1Ecdsa | Scheme.Bip340 | Scheme.TaggedSchnorr | Scheme.P256 |
        Scheme.Ristretto255 =>
      wire.CryptoKeyReason.NotAPoint(scheme(s))
  }

  /** What refused bytes were read as. */
  given WireProjection[Subject, wire.CryptoSubject] = {
    case Subject.SigningKey(s)             => wire.CryptoSubject.SigningKey(scheme(s))
    case Subject.VerifyingKey(s)           => wire.CryptoSubject.VerifyingKey(scheme(s))
    case Subject.Signature(s)              => wire.CryptoSubject.Signature(scheme(s))
    case Subject.Bip340Message             => wire.CryptoSubject.Bip340Message
    case Subject.Bip340AuxiliaryRandomness => wire.CryptoSubject.Bip340AuxiliaryRandomness
    case Subject.NonceRandomness           => wire.CryptoSubject.NonceRandomness
    case Subject.RistrettoSeed             => wire.CryptoSubject.RistrettoSeed
    case Subject.BlsAggregate              => wire.CryptoSubject.BlsAggregate
    case Subject.HashToCurveDst            => wire.CryptoSubject.HashToCurveDst
    case Subject.EcrecoverDigest           => wire.CryptoSubject.EcrecoverDigest
    case Subject.EcrecoverSignature        => wire.CryptoSubject.EcrecoverSignature
  }

  /** A backend call: the Throwable it raised stays the native error's cause. */
  given WireProjection[Operation, wire.CryptoBackendOperation] = {
    case Operation.SecKeyVerify    => wire.CryptoBackendOperation.Secp256k1SecKeyVerify
    case Operation.PubkeyParse     => wire.CryptoBackendOperation.Secp256k1PubkeyParse
    case Operation.Verify          => wire.CryptoBackendOperation.Secp256k1Verify
    case Operation.PrivKeyTweakAdd => wire.CryptoBackendOperation.Secp256k1PrivKeyTweakAdd
    case Operation.PubKeyTweakAdd  => wire.CryptoBackendOperation.Secp256k1PubKeyTweakAdd
    case Operation.SignSchnorr     => wire.CryptoBackendOperation.Secp256k1SignSchnorr
    case Operation.VerifySchnorr   => wire.CryptoBackendOperation.Secp256k1VerifySchnorr
    case Operation.BlsSecret       => wire.CryptoBackendOperation.BlsSecretKey
    case Operation.BlsG1Decode     => wire.CryptoBackendOperation.BlsG1Decode
    case Operation.BlsG2Decode     => wire.CryptoBackendOperation.BlsG2Decode
    case Operation.BlsPublicKey    => wire.CryptoBackendOperation.BlsPublicKey
    case Operation.BlsSign         => wire.CryptoBackendOperation.BlsSign
    case Operation.BlsVerify       => wire.CryptoBackendOperation.BlsVerify
    case Operation.BlsAggregate    => wire.CryptoBackendOperation.BlsAggregate
    case Operation.BlsPairing      => wire.CryptoBackendOperation.BlsPairing
    case Operation.BlsHashToCurve  => wire.CryptoBackendOperation.BlsHashToCurve
    case Operation.BlsMaster       => wire.CryptoBackendOperation.BlsMasterKey
    case Operation.BlsChild        => wire.CryptoBackendOperation.BlsChildKey
    case Operation.EcdsaSign       => wire.CryptoBackendOperation.EcdsaSign
  }

  /**
   * Why bytes are not their subject, in the spec's terms: a decoder's own refusal (a Throwable, a backend failure) stays
   * native, and a ristretto255 signature of the wrong length is a width like any other.
   */
  given WireProjection[EncodingReason, wire.CryptoEncodingReason] = {
    case EncodingReason.Length(expected, actual) => wire.CryptoEncodingReason.Width(expected, actual)
    case EncodingReason.EcdsaScalarRange         => wire.CryptoEncodingReason.ScalarRange
    case EncodingReason.HighS                    => wire.CryptoEncodingReason.HighS
    case EncodingReason.RistrettoLength(actual)  => wire.CryptoEncodingReason.Width(64, actual)
    case EncodingReason.RistrettoElement(cause) =>
      if (identity(cause)) wire.CryptoEncodingReason.Identity else wire.CryptoEncodingReason.NotAPoint
    case EncodingReason.RistrettoScalar(_) => wire.CryptoEncodingReason.ScalarRange
    // a BLS signature's subgroup is checked while it decodes: one coarse reason
    case EncodingReason.BlsDecode(_) | EncodingReason.OutsideG2 => wire.CryptoEncodingReason.NotInGroup
    case EncodingReason.EmptyAggregate                          => wire.CryptoEncodingReason.EmptyAggregate
    case EncodingReason.InvalidDst                              => wire.CryptoEncodingReason.InvalidDst
    case EncodingReason.Recovery(cause)                         => wire.CryptoEncodingReason.Recovery(Ecrecover.Error.view(cause))
  }

  /** Why a key is not a key, in the spec's terms: a decoder's own refusal stays native. */
  given WireProjection[KeyReason, wire.CryptoKeyReason] = {
    case KeyReason.ScalarRange(s)            => wire.CryptoKeyReason.ScalarRange(scheme(s))
    case KeyReason.InvalidPoint(s)           => notAPoint(s)
    case KeyReason.CompressedPoint(s)        => wire.CryptoKeyReason.NotCompressed(scheme(s))
    case KeyReason.Decode(s, cause)          => if (identity(cause)) wire.CryptoKeyReason.Identity(scheme(s)) else notAPoint(s)
    case KeyReason.ScalarDecode(s, _)        => wire.CryptoKeyReason.ScalarRange(scheme(s))
    case KeyReason.Ed25519Bip32Scalar        => wire.CryptoKeyReason.Ed25519Bip32Scalar
    case KeyReason.BlsSubgroup               => notAPoint(Scheme.Bls)
    case KeyReason.Eip2333SeedLength(actual) => wire.CryptoKeyReason.Eip2333SeedLength(actual)
    case KeyReason.Eip2333Index(_)           => wire.CryptoKeyReason.Eip2333Index
    case KeyReason.ZeroNonce                 => wire.CryptoKeyReason.ZeroNonce
    case KeyReason.Recovery(cause)           => wire.CryptoKeyReason.Recovery(Ecrecover.Error.view(cause))
  }

  /** The error as the schema writes it: what a vector pins (conformance.md section 2). */
  given WireProjection[CryptoError, wire.CryptoError] = {
    case InvalidEncoding(subject, reason) =>
      wire.CryptoError.InvalidEncoding(
        WireProjection[Subject, wire.CryptoSubject].wire(subject),
        WireProjection[EncodingReason, wire.CryptoEncodingReason].wire(reason)
      )
    case InvalidKey(reason) => wire.CryptoError.InvalidKey(WireProjection[KeyReason, wire.CryptoKeyReason].wire(reason))
    case BackendFailure(operation, _) =>
      wire.CryptoError.BackendFailure(WireProjection[Operation, wire.CryptoBackendOperation].wire(operation))
  }

  /** `e`'s wire view. */
  def view(e: CryptoError): wire.CryptoError = WireProjection[CryptoError, wire.CryptoError].wire(e)
}
