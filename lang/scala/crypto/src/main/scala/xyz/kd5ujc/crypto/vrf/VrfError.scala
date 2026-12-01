package xyz.kd5ujc.crypto.vrf

import xyz.kd5ujc.models.crypto_errors.VrfErrorKind

/**
 * A VRF refusal (docs/specs/vrf.md section 3). `Malformed` is a wrong length (the input is not a key, proof or seed of
 * the suite at all); `HashToCurveFailed` is hashing to the curve finding no point (for TAI, probability about 2^-256).
 * Its kind is generated from `shared/schemas/crypto-errors.cddl`; [[message]] renders it for presentation only.
 */
enum VrfError {
  case Malformed(subject: VrfError.Subject, expected: Long, actual: Long)
  case InvalidPublicKey, SmallOrderPublicKey, InvalidGamma, NonCanonicalScalar, ChallengeMismatch, KeyMismatch
  case HashToCurveFailed(reason: VrfError.HashToCurveReason)

  def kind: VrfErrorKind = this match {
    case Malformed(_, _, _)   => VrfErrorKind.Malformed
    case InvalidPublicKey     => VrfErrorKind.InvalidPublicKey
    case SmallOrderPublicKey  => VrfErrorKind.SmallOrderPublicKey
    case InvalidGamma         => VrfErrorKind.InvalidGamma
    case NonCanonicalScalar   => VrfErrorKind.NonCanonicalScalar
    case ChallengeMismatch    => VrfErrorKind.ChallengeMismatch
    case KeyMismatch          => VrfErrorKind.KeyMismatch
    case HashToCurveFailed(_) => VrfErrorKind.HashToCurveFailed
  }

  def message: String = this match {
    case Malformed(subject, expected, actual) => s"${subject.label}: expected $expected bytes, got $actual"
    case InvalidPublicKey                     => "the public key is not a point"
    case SmallOrderPublicKey                  => "the public key has small order"
    case InvalidGamma                         => "Gamma is not a point"
    case NonCanonicalScalar                   => "s is not below the group order"
    case ChallengeMismatch                    => "the challenge does not match"
    case KeyMismatch                          => "the stored public key is not the seed's"
    case HashToCurveFailed(reason)            => reason.message
  }
}

object VrfError {

  /** What a `Malformed` refusal's length belongs to. */
  enum Subject {
    case SigningKey(suite: Vrf.Suite)
    case PublicKey(suite: Vrf.Suite)
    case Proof(suite: Vrf.Suite)
    case Seed

    def label: String = this match {
      case SigningKey(suite) => s"${suite.label} signing key"
      case PublicKey(suite)  => s"${suite.label} public key"
      case Proof(suite)      => s"${suite.label} proof"
      case Seed              => "VRF seed"
    }
  }

  enum HashToCurveReason {

    /** TAI: no counter in 0..255 gave a curve point. */
    case CountersExhausted

    /** Elligator 2 (ELL2, draft-03) produced no point. */
    case Elligator2NoPoint

    /** The hashed point's encoding did not decode for proving; the decoder's exception is retained. */
    case PointDecode(cause: Throwable)

    def message: String = this match {
      case CountersExhausted => "no counter in 0..255 gave a curve point"
      case Elligator2NoPoint => "Elligator 2 produced no point"
      case PointDecode(_)    => "the point's encoding did not decode"
    }
  }
}
