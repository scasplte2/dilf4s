package xyz.kd5ujc.accumulators.poseidon

import xyz.kd5ujc.core.canonical.{CanonicalError, CanonicalWire, DecodeFailure, MagnitudeBits, WireProjection}
import xyz.kd5ujc.core.hash.PoseidonError
import xyz.kd5ujc.models.{proofs_errors => wire}

export xyz.kd5ujc.models.proofs_errors.PoseidonMerkleErrorKind

/**
 * Why a Poseidon Merkle proof or tree operation was refused. The kinds, in order, and the wire fields are
 * `shared/schemas/proofs-errors.cddl`'s; `Encoding` carries a native reason with its typed cause. A caller's position
 * or depth can be any size: it is held by its sign and [[MagnitudeBits]], never its digits (docs/specs/conformance.md
 * §8).
 */
enum PoseidonMerkleError {

  /** A position outside the tree, by its sign and bit length. Build it with [[PoseidonMerkleError.position]]. */
  case Position(negative: Boolean, positionBits: Long, depth: Long)

  /**
   * A tree depth outside `1..MaxDepth`: the depth asked for, of any size, by its sign and bit length, never its value.
   * Build it with [[PoseidonMerkleError.depth]].
   */
  case Depth(negative: Boolean, depthBits: Long)
  case OccupiedPosition(positionBits: Long)
  case Encoding(reason: PoseidonMerkleError.EncodingReason)

  /** A proof of `actual` siblings, where the verifier's depth is `expected`. */
  case DepthMismatch(expected: Long, actual: Long)

  def kind: PoseidonMerkleErrorKind = this match {
    case Position(_, _, _)   => PoseidonMerkleErrorKind.Position
    case Depth(_, _)         => PoseidonMerkleErrorKind.Depth
    case OccupiedPosition(_) => PoseidonMerkleErrorKind.OccupiedPosition
    case Encoding(_)         => PoseidonMerkleErrorKind.Encoding
    case DepthMismatch(_, _) => PoseidonMerkleErrorKind.DepthMismatch
  }

  /** A diagnostic for presentation boundaries only. */
  def message: String = this match {
    case Position(_, _, depth) if depth > PoseidonMerkleTree.MaxDepth =>
      s"$depth siblings, more than ${PoseidonMerkleTree.MaxDepth}"
    case Position(negative, bits, depth) =>
      s"a ${if (negative) "negative " else ""}position of $bits bits is outside a tree of depth $depth"
    case Depth(negative, bits)  => s"a ${if (negative) "negative " else ""}depth of $bits bits is outside 1..${PoseidonMerkleTree.MaxDepth}"
    case OccupiedPosition(bits) => s"the position of $bits bits holds a leaf"
    case Encoding(reason)       => reason.message
    case DepthMismatch(expected, actual) => s"$actual siblings, where the depth is $expected"
  }
}

object PoseidonMerkleError {

  /** The refusal of `depth` asked for, outside `1..MaxDepth`: its sign and bit length, from the caller's integer. */
  def depth(depth: BigInt): PoseidonMerkleError = Depth(depth.signum < 0, MagnitudeBits.of(depth).toLong)

  /** The refusal of `position`, outside a tree of `depth` levels: its sign and bit length, from the caller's integer. */
  def position(position: BigInt, depth: Long): PoseidonMerkleError =
    Position(position.signum < 0, MagnitudeBits.of(position).toLong, depth)

  /**
   * The wire views of the family and its typed reasons (proofs-errors.cddl). Each is one exhaustive match, so a native
   * case added here does not compile until it projects. A decoder's refusal, the weight cap's included, is the `Value`
   * it is on the wire.
   */
  given WireProjection[ElementSubject, wire.PoseidonElementSubject] = {
    case ElementSubject.Sibling(index) => wire.PoseidonElementSubject.Sibling(index.toLong)
    case ElementSubject.Leaf           => wire.PoseidonElementSubject.Leaf
    case ElementSubject.Root           => wire.PoseidonElementSubject.Root
    case ElementSubject.Entry(index)   => wire.PoseidonElementSubject.Entry(index.toLong)
  }

  given WireProjection[EncodingReason, wire.PoseidonEncodingReason] = {
    case EncodingReason.Canonical(cause)   => wire.PoseidonEncodingReason.Value(CanonicalWire.refusal(cause))
    case EncodingReason.Decode(cause)      => wire.PoseidonEncodingReason.Value(CanonicalWire.decodeFailure.wire(cause))
    case EncodingReason.ProofWeight(limit) => wire.PoseidonEncodingReason.Value(CanonicalWire.overWeight(limit))
    case EncodingReason.Element(subject, cause) =>
      wire.PoseidonEncodingReason.Element(WireProjection[ElementSubject, wire.PoseidonElementSubject].wire(subject), cause)
  }

  given WireProjection[PoseidonMerkleError, wire.PoseidonMerkleError] = {
    case Position(negative, bits, depth) => wire.PoseidonMerkleError.Position(negative, bits, depth)
    case Depth(negative, depthBits)     => wire.PoseidonMerkleError.Depth(negative, depthBits)
    case OccupiedPosition(positionBits) => wire.PoseidonMerkleError.OccupiedPosition(positionBits)
    case Encoding(reason) => wire.PoseidonMerkleError.Encoding(WireProjection[EncodingReason, wire.PoseidonEncodingReason].wire(reason))
    case DepthMismatch(expected, actual) => wire.PoseidonMerkleError.DepthMismatch(expected, actual)
  }

  /** Which field element was refused. */
  enum ElementSubject {
    case Sibling(index: Int)
    case Leaf
    case Root

    /** A tree entry's leaf, by the entry's index. */
    case Entry(index: Int)

    def label: String = this match {
      case Sibling(index) => s"sibling $index"
      case Leaf           => "the leaf"
      case Root           => "the root"
      case Entry(index)   => s"leaf $index"
    }
  }

  /** A proof that does not decode, or an element outside `[0, r)`. */
  enum EncodingReason {

    /** A proof the generated codec cannot encode. */
    case Canonical(cause: CanonicalError)

    /** A proof the generated codec cannot decode. */
    case Decode(cause: DecodeFailure)

    /** A proof heavier than `limit` (`ProofInput.MaxProofWeight`), refused before it is decoded. */
    case ProofWeight(limit: Long)

    /** A value that is not a field element: named by its subject, its value only by the cause's bit length. */
    case Element(subject: ElementSubject, cause: PoseidonError)

    def message: String = this match {
      case Canonical(cause)                                       => s"the proof does not encode: $cause"
      case Decode(cause)                                          => cause.message
      case ProofWeight(limit)                                     => s"the input weighs over $limit"
      case Element(subject, PoseidonError.NonCanonical(negative, bits)) =>
        s"${subject.label} is outside [0, r) (${if (negative) "negative, " else ""}$bits bits)"
      case Element(subject, PoseidonError.InputCount(count, max)) => s"${subject.label}: $count inputs, not 1..$max"
    }
  }
}
