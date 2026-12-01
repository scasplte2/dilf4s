package xyz.kd5ujc.crypto

import xyz.kd5ujc.crypto.kes.KesError
import xyz.kd5ujc.crypto.keys.KeyError
import xyz.kd5ujc.crypto.signing.CryptoError
import xyz.kd5ujc.crypto.vrf.VrfError
import xyz.kd5ujc.crypto.zk.{Groth16Error, ZkError}
import xyz.kd5ujc.models.kes_vectors.{KesCheck, KesConstruction, KesOutcome}

final case class CryptoFixtureFailure(error: CryptoError | KeyError | VrfError | KesError | ZkError | Groth16Error)
    extends RuntimeException {
  override def getMessage: String = error.toString
}

private[crypto] enum VerificationVerdict {
  case Valid, Invalid, MalformedKey, MalformedSignature
}

private[crypto] enum FixtureInvariant {
  case Verification(expected: VerificationVerdict, actual: VerificationVerdict)
  case KeyDecode(
    expected: Option[xyz.kd5ujc.models.crypto_errors.CryptoErrorKind],
    actual:   Option[xyz.kd5ujc.models.crypto_errors.CryptoErrorKind]
  )
  case Derivation(expected: xyz.kd5ujc.models.crypto_errors.KeyErrorKind, actual: Option[xyz.kd5ujc.models.crypto_errors.KeyErrorKind])
  case Vrf(expected: Option[VrfError], actual: Option[VrfError])
  case Kes(
    construction: KesConstruction,
    check:        KesCheck,
    expected:     Either[KesError, KesOutcome.Literal],
    actual:       Either[KesError, KesOutcome.Literal]
  )
  case MissingKesKey(period: Long)
  case ZkPoint(expected: Either[ZkError, scodec.bits.ByteVector], actual: Either[ZkError, scodec.bits.ByteVector])
  case ZkPairing(expected: Either[ZkError, Boolean], actual: Either[ZkError, Boolean])
  case Groth16(expected: Either[Groth16Error, Unit], actual: Either[Groth16Error, Unit])
  case GethRows(corpus: xyz.kd5ujc.crypto.zk.ZkVectors.GethCorpus, actual: Int)
  case GethPartialPair(width: Long)
  case GethHex(corpus: xyz.kd5ujc.crypto.zk.ZkVectors.GethCorpus, row: Int, field: xyz.kd5ujc.crypto.zk.ZkVectors.GethField)
  case GethPairingOutput(row: Int)
  case Sp1Hex(fixture: xyz.kd5ujc.crypto.zk.ZkVectors.Sp1Fixture, field: xyz.kd5ujc.crypto.zk.ZkVectors.Sp1Field)
  case Sp1Width(
    fixture:  xyz.kd5ujc.crypto.zk.ZkVectors.Sp1Fixture,
    field:    xyz.kd5ujc.crypto.zk.ZkVectors.Sp1Field,
    expected: Long,
    actual:   Long
  )
  case Sp1Empty(fixture: xyz.kd5ujc.crypto.zk.ZkVectors.Sp1Fixture, field: xyz.kd5ujc.crypto.zk.ZkVectors.Sp1Field)
  case Sigma(
    expected: Either[xyz.kd5ujc.crypto.sigma.SigmaError, xyz.kd5ujc.models.sigma_refusal_vectors.SigmaOutcome.Literal],
    actual:   Either[xyz.kd5ujc.crypto.sigma.SigmaError, xyz.kd5ujc.models.sigma_refusal_vectors.SigmaOutcome.Literal]
  )
  case MissingEdwardsPoint, MissingOffCurvePoint, MissingNonCanonicalPoint, NotSmallOrder, PopRejected, DerivationMismatch
}

private[crypto] final case class FixtureViolation(reason: FixtureInvariant) extends RuntimeException {
  override def getMessage: String = reason.toString
}

private[crypto] object FixtureViolation {
  def ensure(condition: Boolean, reason: FixtureInvariant): Unit = Either.cond(condition, (), FixtureViolation(reason)).toTry.get
}
