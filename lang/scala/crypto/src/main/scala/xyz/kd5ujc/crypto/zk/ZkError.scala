package xyz.kd5ujc.crypto.zk

import xyz.kd5ujc.models.crypto_errors.ZkErrorKind

/**
 * A BN254 operation's refusal (docs/specs/zk.md section 1): `Malformed` is a wrong width or a coordinate not below p;
 * `InvalidPoint` a point off the curve or twist, or a G2 point outside the order-r subgroup. Its kind is generated from
 * `shared/schemas/crypto-errors.cddl`; its reasons are structured, and [[message]] renders them for presentation only.
 */
enum ZkError {
  case Malformed(reason: ZkError.MalformedReason)
  case InvalidPoint(reason: ZkError.PointReason)

  def kind: ZkErrorKind = this match {
    case Malformed(_)    => ZkErrorKind.Malformed
    case InvalidPoint(_) => ZkErrorKind.InvalidPoint
  }

  def message: String = this match {
    case Malformed(reason)    => reason.message
    case InvalidPoint(reason) => reason.message
  }
}

object ZkError {

  enum Group(val label: String) {
    case G1 extends Group("G1")
    case G2 extends Group("G2")
  }

  /** An engine operation. */
  enum Operation(val label: String) {
    case Add extends Operation("addition")
    case Mul extends Operation("multiplication")
    case Pairing extends Operation("pairing")
  }

  /** An exact-width encoding an operation reads. */
  enum Encoding(val label: String) {
    case G1Point extends Encoding("a G1 point")
    case G2Point extends Encoding("a G2 point")
    case Scalar extends Encoding("a scalar")
  }

  /** A base-field coordinate of an encoding, or of an Fp2 element built from integers. */
  enum Coordinate(val label: String) {
    case G1X extends Coordinate("G1 x")
    case G1Y extends Coordinate("G1 y")
    case G2XImag extends Coordinate("G2 x.imag")
    case G2XReal extends Coordinate("G2 x.real")
    case G2YImag extends Coordinate("G2 y.imag")
    case G2YReal extends Coordinate("G2 y.real")
    case Fp2Real extends Coordinate("Fp2 real")
    case Fp2Imag extends Coordinate("Fp2 imaginary")
  }

  enum MalformedReason {
    case Width(encoding: Encoding, expected: Long, actual: Long)

    /** Pairing input that is not whole 192-byte `(G1, G2)` pairs. */
    case PairingInputWidth(actual: Long)
    case NonCanonical(coordinate: Coordinate)

    /** gnark refused a coordinate as not below p, without naming it. */
    case GnarkNonCanonical

    /** gnark refused a pairing input of `actual` bytes as not whole pairs (its `INVALID_INPUT_PAIRING_LENGTH`). */
    case GnarkPairingLength(actual: Long)

    /** gnark's pairing failed inside the library (its `PAIRING_CHECK_ERROR`), not by the product being other than one. */
    case GnarkPairingError

    /** gnark refused the output buffer's width (its `INVALID_OUTPUT_LENGTH`). */
    case GnarkOutputLength(width: Int)

    /** gnark returned a status that `operation` does not have (a pairing status from an addition, or an unknown one). */
    case GnarkUnexpected(operation: Operation, status: Int, inputWidth: Long)

    /** The native gnark call failed with an exception, retained as the cause. */
    case GnarkFailure(cause: Throwable)

    def message: String = this match {
      case Width(encoding, expected, actual) => s"${encoding.label} must be $expected bytes, got $actual"
      case PairingInputWidth(actual)         => s"pairing input must be a multiple of 192 bytes, got $actual"
      case NonCanonical(coordinate)          => s"${coordinate.label} is not a canonical field element"
      case GnarkNonCanonical                 => "a coordinate is not a canonical field element"
      case GnarkPairingLength(actual)        => s"gnark refused a $actual-byte pairing input"
      case GnarkPairingError                 => "gnark's pairing check failed"
      case GnarkOutputLength(width)          => s"gnark refused a $width-byte output buffer"
      case GnarkUnexpected(operation, status, inputWidth) =>
        s"gnark's ${operation.label} of $inputWidth input bytes returned status $status"
      case GnarkFailure(cause) => s"gnark: ${Option(cause.getMessage).getOrElse("the native call failed")}"
    }
  }

  enum PointReason {
    case NotOnCurve(group: Group)

    /** A G2 point on the twist outside the order-r subgroup. */
    case NotInSubgroup

    /** gnark refused a pairing's point as off its curve, without naming its group. */
    case GnarkNotOnCurve

    /** gnark's subgroup-check status from an operation that reads no G2 point (an addition or multiplication). */
    case GnarkUnexpected(operation: Operation, status: Int, inputWidth: Long)

    def message: String = this match {
      case NotOnCurve(Group.G1) => "G1 point is not on the curve"
      case NotOnCurve(Group.G2) => "G2 point is not on the twist"
      case NotInSubgroup        => "G2 point is not in the order-r subgroup"
      case GnarkNotOnCurve      => "a point is not on the curve"
      case GnarkUnexpected(operation, status, inputWidth) =>
        s"gnark's ${operation.label} of $inputWidth input bytes returned status $status, a pairing's subgroup check"
    }
  }
}
