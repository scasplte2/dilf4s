package xyz.kd5ujc.crypto.zk

import xyz.kd5ujc.core.canonical.WireProjection
import xyz.kd5ujc.models.crypto_errors.Groth16ErrorKind
import xyz.kd5ujc.models.{crypto_errors => wire}

/**
 * A Groth16 refusal (docs/specs/zk.md section 2). `Malformed` is a wrong shape (lengths, non-canonical field elements);
 * `InvalidProof` well-formed but invalid (off-curve, outside the subgroup, the identity, or an input outside Fr);
 * `Rejected` a wrapper's framing check (SP1's selector, exit code or VK root). A BN254 refusal inside the check is
 * retained as its typed reason. Its kind is generated from `shared/schemas/crypto-errors.cddl`, and it projects onto its
 * generated wire view ([[Groth16Error.wireProjection]]); [[message]] renders it for presentation only.
 */
enum Groth16Error {
  case Malformed(reason: Groth16Error.MalformedReason)
  case InvalidProof(reason: Groth16Error.InvalidReason)
  case PairingCheckFailed
  case Rejected(reason: Groth16Error.Framing)

  def kind: Groth16ErrorKind = this match {
    case Malformed(_)       => Groth16ErrorKind.Malformed
    case InvalidProof(_)    => Groth16ErrorKind.InvalidProof
    case PairingCheckFailed => Groth16ErrorKind.PairingCheckFailed
    case Rejected(_)        => Groth16ErrorKind.Rejected
  }

  def message: String = this match {
    case Malformed(reason)    => reason.message
    case InvalidProof(reason) => reason.message
    case PairingCheckFailed   => "the pairing check failed"
    case Rejected(reason)     => reason.message
  }
}

object Groth16Error {

  /** An exact-width input of a Groth16 check. */
  enum Subject(val label: String, val view: wire.Groth16Subject) {
    case Proof extends Subject("a proof", wire.Groth16Subject.Proof)
    case ProgramVKey extends Subject("programVKey", wire.Groth16Subject.ProgramVKey)
    case Sp1ProofBytes extends Subject("proofBytes", wire.Groth16Subject.ProofBytes)
  }

  /** A proof's points: `A`, `B` and `C`. */
  enum ProofPoint(val label: String, val view: wire.Groth16ProofPoint) {
    case A extends ProofPoint("A", wire.Groth16ProofPoint.A)
    case B extends ProofPoint("B", wire.Groth16ProofPoint.B)
    case C extends ProofPoint("C", wire.Groth16ProofPoint.C)
  }

  /** The coordinates of `A`, read to negate it. */
  enum ProofCoordinate(val label: String, val view: wire.Groth16Coordinate) {
    case AX extends ProofCoordinate("A.x", wire.Groth16Coordinate.AX)
    case AY extends ProofCoordinate("A.y", wire.Groth16Coordinate.AY)
  }

  enum MalformedReason {
    case Width(subject: Subject, expected: Long, actual: Long)

    /** A verifying key without the constant IC point. */
    case EmptyIc
    case NonCanonical(coordinate: ProofCoordinate)
    case InputCount(expected: Int, actual: Int)

    /** A malformed BN254 encoding met by the engine: its refusal, retained. */
    case Curve(cause: ZkError.Malformed)

    def message: String = this match {
      case Width(subject, expected, actual) => s"${subject.label} must be $expected bytes, got $actual"
      case EmptyIc                          => "a verifying key needs at least the constant IC point"
      case NonCanonical(coordinate)         => s"${coordinate.label} is not a canonical field element"
      case InputCount(expected, actual)     => s"expected $expected public inputs, got $actual"
      case Curve(cause)                     => cause.message
    }
  }

  enum InvalidReason {
    case Identity(point: ProofPoint)

    /** The first public input, by its index, that is not in Fr. */
    case InputNotInField(index: Int)

    /** An invalid BN254 point met by the engine: its refusal, retained. */
    case Curve(cause: ZkError.InvalidPoint)

    def message: String = this match {
      case Identity(point)        => s"${point.label} is the identity"
      case InputNotInField(index) => s"public input $index is not in Fr"
      case Curve(cause)           => cause.message
    }
  }

  /** SP1's framing of a proof, checked before the proof itself. */
  enum Framing(val message: String, val view: wire.Groth16Framing) {
    case Selector extends Framing("wrong verifier selector", wire.Groth16Framing.Selector)
    case ExitCode extends Framing("non-zero exit code", wire.Groth16Framing.ExitCode)
    case VkRoot extends Framing("wrong VK root", wire.Groth16Framing.VkRoot)
  }

  /** A BN254 refusal inside a Groth16 check: a malformed encoding is malformed, an invalid point an invalid proof. */
  def of(e: ZkError): Groth16Error = e match {
    case malformed: ZkError.Malformed  => Malformed(MalformedReason.Curve(malformed))
    case invalid: ZkError.InvalidPoint => InvalidProof(InvalidReason.Curve(invalid))
  }

  private val malformedView: WireProjection[MalformedReason, wire.Groth16MalformedReason] = {
    case MalformedReason.Width(subject, expected, actual) => wire.Groth16MalformedReason.Width(subject.view, None, expected, actual)
    case MalformedReason.EmptyIc                          => wire.Groth16MalformedReason.EmptyIc
    case MalformedReason.NonCanonical(coordinate)         => wire.Groth16MalformedReason.NonCanonical(coordinate.view)
    case MalformedReason.InputCount(expected, actual)     => wire.Groth16MalformedReason.InputCount(expected.toLong, actual.toLong)
    case MalformedReason.Curve(cause)                     => wire.Groth16MalformedReason.Curve(ZkError.malformedView.wire(cause.reason))
  }

  private val invalidView: WireProjection[InvalidReason, wire.Groth16InvalidReason] = {
    case InvalidReason.Identity(point)        => wire.Groth16InvalidReason.Identity(point.view)
    case InvalidReason.InputNotInField(index) => wire.Groth16InvalidReason.InputNotInField(index.toLong)
    case InvalidReason.Curve(cause)           => wire.Groth16InvalidReason.Curve(ZkError.pointView.wire(cause.reason))
  }

  /** The wire view of a refusal: what a vector pins (conformance.md section 6). */
  given wireProjection: WireProjection[Groth16Error, wire.Groth16Error] = {
    case Malformed(reason)    => wire.Groth16Error.Malformed(malformedView.wire(reason))
    case InvalidProof(reason) => wire.Groth16Error.InvalidProof(invalidView.wire(reason))
    case PairingCheckFailed   => wire.Groth16Error.PairingCheckFailed
    case Rejected(framing)    => wire.Groth16Error.Rejected(framing.view)
  }
}
