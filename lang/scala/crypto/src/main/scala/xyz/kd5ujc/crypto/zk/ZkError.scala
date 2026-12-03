package xyz.kd5ujc.crypto.zk

import xyz.kd5ujc.core.canonical.WireProjection
import xyz.kd5ujc.models.crypto_errors.ZkErrorKind
import xyz.kd5ujc.models.{crypto_errors => wire}

/**
 * A BN254 operation's refusal (docs/specs/zk.md section 1): `Malformed` is a wrong width or a coordinate not below p;
 * `InvalidPoint` a point off the curve or twist, or a G2 point outside the order-r subgroup. Its kind is generated from
 * `shared/schemas/crypto-errors.cddl`; its reasons are structured, it projects onto its generated wire view
 * ([[ZkError.wireProjection]]), and [[message]] renders it for presentation only.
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

  enum Group(val label: String, val view: wire.ZkGroup) {
    case G1 extends Group("G1", wire.ZkGroup.G1)
    case G2 extends Group("G2", wire.ZkGroup.G2)
  }

  /** An engine operation. */
  enum Operation(val label: String, val view: wire.ZkOperation) {
    case Add extends Operation("addition", wire.ZkOperation.Add)
    case Mul extends Operation("multiplication", wire.ZkOperation.Mul)
    case Pairing extends Operation("pairing", wire.ZkOperation.Pairing)
  }

  /** An exact-width encoding an operation reads. */
  enum Encoding(val label: String, val view: wire.ZkEncoding) {
    case G1Point extends Encoding("a G1 point", wire.ZkEncoding.G1Point)
    case G2Point extends Encoding("a G2 point", wire.ZkEncoding.G2Point)
    case Scalar extends Encoding("a scalar", wire.ZkEncoding.Scalar)
  }

  /** A base-field coordinate of an encoding, or of an Fp2 element built from integers. */
  enum Coordinate(val label: String, val view: wire.ZkCoordinate) {
    case G1X extends Coordinate("G1 x", wire.ZkCoordinate.G1X)
    case G1Y extends Coordinate("G1 y", wire.ZkCoordinate.G1Y)
    case G2XImag extends Coordinate("G2 x.imag", wire.ZkCoordinate.G2XImag)
    case G2XReal extends Coordinate("G2 x.real", wire.ZkCoordinate.G2XReal)
    case G2YImag extends Coordinate("G2 y.imag", wire.ZkCoordinate.G2YImag)
    case G2YReal extends Coordinate("G2 y.real", wire.ZkCoordinate.G2YReal)
    case Fp2Real extends Coordinate("Fp2 real", wire.ZkCoordinate.Fp2Real)
    case Fp2Imag extends Coordinate("Fp2 imaginary", wire.ZkCoordinate.Fp2Imag)
  }

  enum MalformedReason {
    case Width(encoding: Encoding, expected: Long, actual: Long)

    /** Pairing input that is not whole 192-byte `(G1, G2)` pairs. */
    case PairingInputWidth(actual: Long)
    case NonCanonical(coordinate: Coordinate)

    /**
     * The gnark engine only: the library returned a status other than success that is not a point's (a coordinate not
     * below p, which it does not name; a pairing input of other than whole pairs; its pairing's own failure; the output
     * buffer's width; or a status the operation does not have). Its wire view is the same.
     */
    case Backend(operation: Operation, status: Int, inputWidth: Long)

    /** The gnark engine only: the native call failed with an exception, retained as the cause. */
    case BackendFailure(operation: Operation, inputWidth: Long, cause: Throwable)

    def message: String = this match {
      case Width(encoding, expected, actual) => s"${encoding.label} must be $expected bytes, got $actual"
      case PairingInputWidth(actual)         => s"pairing input must be a multiple of 192 bytes, got $actual"
      case NonCanonical(coordinate)          => s"${coordinate.label} is not a canonical field element"
      case Backend(operation, status, inputWidth) =>
        s"gnark's ${operation.label} of $inputWidth input bytes returned status $status"
      case BackendFailure(operation, inputWidth, _) => s"gnark's ${operation.label} of $inputWidth input bytes failed"
    }
  }

  enum PointReason {
    case NotOnCurve(group: Group)

    /** A G2 point on the twist outside the order-r subgroup. */
    case NotInSubgroup

    /**
     * The gnark engine only: a point status the library does not place (a pairing's point off its curve, in G1 or G2),
     * or a subgroup status from an operation that reads no G2 point. Its wire view is the same.
     */
    case Backend(operation: Operation, status: Int, inputWidth: Long)

    def message: String = this match {
      case NotOnCurve(Group.G1) => "G1 point is not on the curve"
      case NotOnCurve(Group.G2) => "G2 point is not on the twist"
      case NotInSubgroup        => "G2 point is not in the order-r subgroup"
      case Backend(operation, status, inputWidth) =>
        s"gnark's ${operation.label} of $inputWidth input bytes refused a point with status $status"
    }
  }

  /** The wire view of a malformed input's reason. */
  val malformedView: WireProjection[MalformedReason, wire.ZkMalformedReason] = {
    case MalformedReason.Width(encoding, expected, actual) => wire.ZkMalformedReason.Width(encoding.view, expected, actual)
    case MalformedReason.PairingInputWidth(actual)         => wire.ZkMalformedReason.PairingInputWidth(actual)
    case MalformedReason.NonCanonical(coordinate)          => wire.ZkMalformedReason.NonCanonical(coordinate.view)
    case MalformedReason.Backend(operation, status, inputWidth) =>
      wire.ZkMalformedReason.Backend(operation.view, status, inputWidth)
    case MalformedReason.BackendFailure(operation, inputWidth, _) =>
      wire.ZkMalformedReason.BackendFailure(operation.view, inputWidth)
  }

  /** The wire view of an invalid point's reason. */
  val pointView: WireProjection[PointReason, wire.ZkPointReason] = {
    case PointReason.NotOnCurve(group)                      => wire.ZkPointReason.NotOnCurve(group.view)
    case PointReason.NotInSubgroup                          => wire.ZkPointReason.NotInSubgroup
    case PointReason.Backend(operation, status, inputWidth) => wire.ZkPointReason.Backend(operation.view, status, inputWidth)
  }

  /** The wire view of a refusal: what a vector pins (conformance.md section 6). */
  given wireProjection: WireProjection[ZkError, wire.ZkError] = {
    case Malformed(reason)    => wire.ZkError.Malformed(malformedView.wire(reason))
    case InvalidPoint(reason) => wire.ZkError.InvalidPoint(pointView.wire(reason))
  }
}
