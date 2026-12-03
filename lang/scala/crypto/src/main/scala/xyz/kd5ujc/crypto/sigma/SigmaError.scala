package xyz.kd5ujc.crypto.sigma

import xyz.kd5ujc.core.canonical.{ValueKind, WireProjection}
import xyz.kd5ujc.models.codec_errors.{ValueKind => WireValueKind}
import xyz.kd5ujc.models.crypto_errors

export xyz.kd5ujc.models.crypto_errors.SigmaErrorKind

/**
 * Malformed sigma input (docs/specs/sigma.md section 6); a well-formed proof that fails remains Right(false). Its kind is
 * generated from `shared/schemas/crypto-errors.cddl`, and it projects onto its generated wire view
 * ([[SigmaError.wireProjection]]); [[message]] renders it for presentation only.
 */
enum SigmaError {
  case InvalidProposition(reason: SigmaError.PropositionReason)
  case InvalidPoint(role: SigmaError.PointRole, cause: Secp256k1Group.DecodeError)
  case ProofLength(expected: Long, actual: Long)
  case ResponseOutOfRange

  def kind: SigmaErrorKind = this match {
    case InvalidProposition(_) => SigmaErrorKind.InvalidProposition
    case InvalidPoint(_, _)    => SigmaErrorKind.InvalidPoint
    case ProofLength(_, _)     => SigmaErrorKind.ProofLength
    case ResponseOutOfRange    => SigmaErrorKind.ResponseOutOfRange
  }

  def message: String = this match {
    case InvalidProposition(reason)    => reason.message
    case InvalidPoint(role, cause)     => s"${role.wire}: ${cause.message}"
    case ProofLength(expected, actual) => s"a proof of this proposition is $expected bytes, got $actual"
    case ResponseOutOfRange            => "a response must be below the group order"
  }
}

object SigmaError {
  enum PointRole(val wire: String, val view: crypto_errors.SigmaPointRole) {
    case PublicKey extends PointRole("pk", crypto_errors.SigmaPointRole.Pk)
    case G extends PointRole("g", crypto_errors.SigmaPointRole.G)
    case H extends PointRole("h", crypto_errors.SigmaPointRole.H)
    case U extends PointRole("u", crypto_errors.SigmaPointRole.U)
    case V extends PointRole("v", crypto_errors.SigmaPointRole.V)
  }

  enum PropositionKind(val wire: String, val fields: Vector[String], val view: crypto_errors.SigmaPropositionType) {
    case Dlog extends PropositionKind("dlog", Vector("pk"), crypto_errors.SigmaPropositionType.Dlog)
    case DhTuple extends PropositionKind("dhtuple", Vector("g", "h", "u", "v"), crypto_errors.SigmaPropositionType.Dhtuple)
    case And extends PropositionKind("and", Vector("children"), crypto_errors.SigmaPropositionType.And)
    case Or extends PropositionKind("or", Vector("children"), crypto_errors.SigmaPropositionType.Or)
    case Threshold extends PropositionKind("threshold", Vector("k", "children"), crypto_errors.SigmaPropositionType.Threshold)
  }

  enum PropositionReason {
    case Identity(role: PointRole)
    case Depth(max: Int)
    case Leaves(max: Int)
    case Threshold(k: Int, children: Int)
    case EmptyChildren
    case Children(max: Int)
    case Weight(max: Long)
    case PointBytes(role: PointRole, actual: Option[ValueKind])
    case ChildrenArray, ThresholdInteger, UnknownType, ExpectedObject
    case Fields(kind: PropositionKind, actualCount: Int)

    def message: String = this match {
      case Identity(role)      => s"${role.wire} is the identity, for which anyone can prove knowledge (w = 0)"
      case Depth(n)            => s"a proposition nests at most $n deep"
      case Leaves(n)           => s"a proposition has at most $n leaves"
      case Threshold(k, n)     => s"a threshold needs 1 <= k <= $n children, got k = $k"
      case EmptyChildren       => "a connective needs at least one child: an empty one holds for anyone"
      case Children(n)         => s"a connective has at most $n children"
      case Weight(n)           => s"a proposition weighs at most $n"
      case PointBytes(role, _) => s"${role.wire} must be bytes"
      case ChildrenArray       => "children must be an array"
      case ThresholdInteger    => "k must be an integer"
      case UnknownType         => "a proposition's type is dlog, dhtuple, and, or or threshold"
      case ExpectedObject      => "a proposition is an object"
      case Fields(kind, _)     => s"${kind.wire} takes exactly the fields ${kind.fields.mkString(", ")}"
    }
  }

  private def kindView(k: ValueKind): WireValueKind = k match {
    case ValueKind.Null     => WireValueKind.Null
    case ValueKind.Bool     => WireValueKind.Bool
    case ValueKind.Int      => WireValueKind.Int
    case ValueKind.Rational => WireValueKind.Rational
    case ValueKind.Text     => WireValueKind.Text
    case ValueKind.Bytes    => WireValueKind.Bytes
    case ValueKind.Array    => WireValueKind.Array
    case ValueKind.Map      => WireValueKind.Map
  }

  private val reasonView: WireProjection[PropositionReason, crypto_errors.SigmaPropositionReason] = {
    case PropositionReason.Identity(role)            => crypto_errors.SigmaPropositionReason.Identity(role.view)
    case PropositionReason.Depth(max)                => crypto_errors.SigmaPropositionReason.Depth(max.toLong)
    case PropositionReason.Leaves(max)               => crypto_errors.SigmaPropositionReason.Leaves(max.toLong)
    case PropositionReason.Threshold(k, children)    => crypto_errors.SigmaPropositionReason.Threshold(k.toLong, children.toLong)
    case PropositionReason.EmptyChildren             => crypto_errors.SigmaPropositionReason.EmptyChildren
    case PropositionReason.Children(max)             => crypto_errors.SigmaPropositionReason.Children(max.toLong)
    case PropositionReason.Weight(max)               => crypto_errors.SigmaPropositionReason.Weight(max)
    case PropositionReason.PointBytes(role, actual)  => crypto_errors.SigmaPropositionReason.PointBytes(role.view, actual.map(kindView))
    case PropositionReason.ChildrenArray             => crypto_errors.SigmaPropositionReason.ChildrenArray
    case PropositionReason.ThresholdInteger          => crypto_errors.SigmaPropositionReason.ThresholdInteger
    case PropositionReason.UnknownType               => crypto_errors.SigmaPropositionReason.UnknownType
    case PropositionReason.ExpectedObject            => crypto_errors.SigmaPropositionReason.ExpectedObject
    case PropositionReason.Fields(kind, actualCount) => crypto_errors.SigmaPropositionReason.Fields(kind.view, actualCount.toLong)
  }

  /** The wire view of a refusal: what a vector pins (conformance.md section 6). */
  given wireProjection: WireProjection[SigmaError, crypto_errors.SigmaError] = {
    case InvalidProposition(reason) => crypto_errors.SigmaError.InvalidProposition(reasonView.wire(reason))
    case InvalidPoint(role, cause) =>
      crypto_errors.SigmaError
        .InvalidPoint(role.view, WireProjection[Secp256k1Group.DecodeError, crypto_errors.GroupDecodeReason].wire(cause))
    case ProofLength(expected, actual) => crypto_errors.SigmaError.ProofLength(expected, actual)
    case ResponseOutOfRange            => crypto_errors.SigmaError.ResponseOutOfRange
  }
}
