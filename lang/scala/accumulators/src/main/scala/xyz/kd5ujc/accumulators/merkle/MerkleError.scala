package xyz.kd5ujc.accumulators.merkle

import xyz.kd5ujc.core.canonical.{CanonicalError, DecodeFailure}
import xyz.kd5ujc.core.hash.HashError

import scodec.bits.ByteVector

export xyz.kd5ujc.models.proofs_errors.{MerkleErrorKind, MerklePosition}

/**
 * Why a Merkle proof failed. The kinds, in order, and the wire fields are `shared/schemas/proofs-errors.cddl`'s; the
 * payloads are native: roots as their bytes, reasons as closed cases, and decoder and hash refusals as their typed
 * causes. `InvalidProof` and `RootMismatch` are a well-formed proof that proves something else. A claimed leaf heavier
 * than `ProofInput.MaxProofWeight` is `TooLarge`, refused before it is hashed.
 */
enum MerkleError {
  case IndexOutOfRange(index: MerklePosition, size: MerklePosition)
  case InvalidSizes(oldSize: MerklePosition, newSize: MerklePosition)
  case InvalidProof(reason: MerkleError.ProofReason)
  case RootMismatch(expected: ByteVector, computed: ByteVector)
  case Encoding(reason: MerkleError.EncodingReason)
  case TooLarge(limit: Long)

  def kind: MerkleErrorKind = this match {
    case IndexOutOfRange(_, _) => MerkleErrorKind.IndexOutOfRange
    case InvalidSizes(_, _)    => MerkleErrorKind.InvalidSizes
    case InvalidProof(_)       => MerkleErrorKind.InvalidProof
    case RootMismatch(_, _)    => MerkleErrorKind.RootMismatch
    case Encoding(_)           => MerkleErrorKind.Encoding
    case TooLarge(_)           => MerkleErrorKind.TooLarge
  }

  /** A diagnostic for presentation boundaries only. */
  def message: String = this match {
    case IndexOutOfRange(index, size)     => s"index $index is outside a tree of size $size"
    case InvalidSizes(oldSize, newSize)   => s"old size $oldSize is outside 0..$newSize"
    case InvalidProof(reason)             => reason.message
    case RootMismatch(expected, computed) => s"the proof's root is ${computed.toHex}, not ${expected.toHex}"
    case Encoding(reason)                 => reason.message
    case TooLarge(limit)                  => s"over the weight limit $limit"
  }
}

object MerkleError {

  /**
   * A mismatch holding detached, digest-width copies of both roots: a digest can be a view of a larger caller buffer,
   * and a refusal must not keep it reachable (docs/specs/conformance.md §8).
   */
  def rootMismatch(expected: ByteVector, computed: ByteVector): MerkleError = RootMismatch(expected.copy, computed.copy)

  /** Which proof a path belongs to. */
  enum ProofForm {
    case Inclusion, Consistency

    def label: String = this match {
      case Inclusion   => "the tree size"
      case Consistency => "the sizes"
    }
  }

  /** A path of the wrong length for its sizes, or an empty-tree case that does not hold (RFC 9162 §2.1). */
  enum ProofReason {
    case PathTooShort(proof: ProofForm)
    case PathTooLong(proof: ProofForm)

    /** A consistency proof from size 0 with a path, or an old root other than the empty tree's. */
    case EmptyOldTree

    /** A consistency proof between equal sizes with a path, or with different roots. */
    case EqualSizes

    /** A consistency proof between different sizes with no path. */
    case EmptyPath

    def message: String = this match {
      case PathTooShort(proof) => s"path is too short for ${proof.label}"
      case PathTooLong(proof)  => s"path is too long for ${proof.label}"
      case EmptyOldTree        => "size 0 needs an empty proof and the empty root"
      case EqualSizes          => "equal sizes need an empty proof and equal roots"
      case EmptyPath           => "empty consistency path"
    }
  }

  /** Which digest did not decode. */
  enum DigestSubject {

    /** A proof path's element, by its index. */
    case Path(index: Int)

    /** A caller's leaf hash, by its index in the list of leaves. */
    case LeafHashes(index: Int)

    /** The leaf hash an inclusion is checked for. */
    case LeafHash

    case Root, OldRoot, NewRoot

    /** The root of a `merkle_verify` head. */
    case HeadRoot

    def label: String = this match {
      case Path(index)       => s"path element $index"
      case LeafHashes(index) => s"leaf hash $index"
      case LeafHash          => "leaf hash"
      case Root              => "root"
      case OldRoot           => "old root"
      case NewRoot           => "new root"
      case HeadRoot          => "head.root"
    }
  }

  /** A proof or head whose encoding does not decode. */
  enum EncodingReason {

    /** A proof the generated codec cannot encode. */
    case Canonical(cause: CanonicalError)

    /** A proof the generated codec cannot decode. */
    case Decode(cause: DecodeFailure)

    /** A digest of the wrong length for the hash. */
    case InvalidDigest(subject: DigestSubject, cause: HashError)

    /** A proof heavier than `limit` (`ProofInput.MaxProofWeight`), refused before it is decoded. */
    case ProofWeight(limit: Long)

    /** A `merkle_verify` head whose size is negative: not a tree size. */
    case HeadSize(size: Long)

    def message: String = this match {
      case Canonical(cause)              => s"the proof does not encode: $cause"
      case Decode(cause)                 => cause.message
      case InvalidDigest(subject, cause) => s"${subject.label}: $cause"
      case ProofWeight(limit)            => s"the input weighs over $limit"
      case HeadSize(size)                => s"head.size $size is not a tree size"
    }
  }
}
