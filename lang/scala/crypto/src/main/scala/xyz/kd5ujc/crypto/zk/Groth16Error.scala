package xyz.kd5ujc.crypto.zk

import xyz.kd5ujc.models.crypto_errors.Groth16ErrorKind

/**
 * A Groth16 refusal (docs/specs/zk.md section 2). `Malformed` is a wrong shape (lengths, non-canonical field elements);
 * `InvalidProof` well-formed but invalid (off-curve, outside the subgroup, the identity, or an input outside Fr);
 * `Rejected` a wrapper's framing check (SP1's selector, exit code or VK root). A BN254 refusal inside the check is
 * retained as its typed reason. Its kind is generated from `shared/schemas/crypto-errors.cddl`; [[message]] renders it
 * for presentation only.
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
  enum Subject(val label: String) {
    case Proof extends Subject("a proof")
    case ProgramVKey extends Subject("programVKey")
    case Sp1ProofBytes extends Subject("proofBytes")
  }

  /** A proof's points: `A`, `B` and `C`. */
  enum ProofPoint(val label: String) {
    case A extends ProofPoint("A")
    case B extends ProofPoint("B")
    case C extends ProofPoint("C")
  }

  /** The coordinates of `A`, read to negate it. */
  enum ProofCoordinate(val label: String) {
    case AX extends ProofCoordinate("A.x")
    case AY extends ProofCoordinate("A.y")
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
  enum Framing(val message: String) {
    case Selector extends Framing("wrong verifier selector")
    case ExitCode extends Framing("non-zero exit code")
    case VkRoot extends Framing("wrong VK root")
  }

  /** A BN254 refusal inside a Groth16 check: a malformed encoding is malformed, an invalid point an invalid proof. */
  def of(e: ZkError): Groth16Error = e match {
    case malformed: ZkError.Malformed  => Malformed(MalformedReason.Curve(malformed))
    case invalid: ZkError.InvalidPoint => InvalidProof(InvalidReason.Curve(invalid))
  }
}
