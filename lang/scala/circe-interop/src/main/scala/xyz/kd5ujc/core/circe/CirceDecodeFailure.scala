package xyz.kd5ujc.core.circe

import xyz.kd5ujc.core.canonical.Preview

import io.circe.DecodingFailure
import io.circe.DecodingFailure.Reason

/** Retains circe's typed refusal while keeping its diagnostic rendering bounded. */
final case class CirceDecodeFailure(original: DecodingFailure) extends RuntimeException("circe decoder refusal", original, true, false) {
  override def getMessage: String = {
    val where = original.pathToRootString.fold("")(p => s" at ${Preview.of(p)}")
    original.reason match {
      case Reason.WrongTypeExpectation(expected, json) => s"expected ${Preview.of(expected).short}, got ${json.name}$where"
      case Reason.MissingField                         => s"missing field$where"
      case Reason.CustomReason(message)                => s"${Preview.of(message)}$where"
    }
  }

  override def toString: String = s"CirceDecodeFailure($getMessage)"
}
