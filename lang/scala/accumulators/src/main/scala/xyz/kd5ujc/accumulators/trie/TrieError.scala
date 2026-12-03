package xyz.kd5ujc.accumulators.trie

import xyz.kd5ujc.core.canonical.{CanonicalError, CanonicalWire, DecodeFailure, WireProjection}
import xyz.kd5ujc.core.hash.HashError
import xyz.kd5ujc.models.{proofs_errors => wire}

import scodec.bits.ByteVector

export xyz.kd5ujc.models.proofs_errors.TrieErrorKind

/**
 * Why a trie operation failed. The kinds, in order, and the wire fields are `shared/schemas/proofs-errors.cddl`'s; the
 * payloads are native: digests as their bytes, reasons and queries as closed cases, and decoder and hash refusals as
 * their typed causes. `TooLarge` is over `ProofInput.MaxProofWeight` in weight: claimed values a verifier would hash,
 * or a proof a producer would emit that every verifier refuses.
 */
enum TrieError {
  case InvalidKey(reason: TrieError.KeyReason)
  case MissingNode(hash: ByteVector)
  case InvalidNode(reason: TrieError.NodeReason)
  case InvalidProof(reason: TrieError.ProofReason)
  case RootMismatch(expected: ByteVector, computed: ByteVector)
  case Encoding(reason: TrieError.EncodingReason)
  case NotCovered(query: TrieError.Query)
  case TooLarge(limit: Long)

  def kind: TrieErrorKind = this match {
    case InvalidKey(_)      => TrieErrorKind.InvalidKey
    case MissingNode(_)     => TrieErrorKind.MissingNode
    case InvalidNode(_)     => TrieErrorKind.InvalidNode
    case InvalidProof(_)    => TrieErrorKind.InvalidProof
    case RootMismatch(_, _) => TrieErrorKind.RootMismatch
    case Encoding(_)        => TrieErrorKind.Encoding
    case NotCovered(_)      => TrieErrorKind.NotCovered
    case TooLarge(_)        => TrieErrorKind.TooLarge
  }

  /** A diagnostic for presentation boundaries only. */
  def message: String = this match {
    case InvalidKey(reason)               => reason.message
    case MissingNode(hash)                => s"no node under ${hash.toHex}"
    case InvalidNode(reason)              => reason.message
    case InvalidProof(reason)             => reason.message
    case RootMismatch(expected, computed) => s"the proof's root is ${computed.toHex}, not ${expected.toHex}"
    case Encoding(reason)                 => reason.message
    case NotCovered(query)                => query.label
    case TooLarge(limit)                  => s"over the weight limit $limit"
  }
}

object TrieError {

  /**
   * A mismatch holding detached, digest-width copies of both roots: a digest can be a view of a larger caller buffer,
   * and a refusal must not keep it reachable (docs/specs/conformance.md §8).
   */
  def rootMismatch(expected: ByteVector, computed: ByteVector): TrieError = RootMismatch(expected.copy, computed.copy)

  /** A missing node, by a detached copy of its hash's bytes. */
  def missingNode(hash: ByteVector): TrieError = MissingNode(hash.copy)

  /**
   * The wire views of the family and its typed reasons (proofs-errors.cddl). Each is one exhaustive match, so a native
   * case added here does not compile until it projects. A digest is named by its hex, and a decoder's refusal, the
   * weight cap's included, as the `Value` it is on the wire.
   */
  given WireProjection[KeyMode, wire.TrieKeyMode] = {
    case f: KeyMode.Fixed    => wire.TrieKeyMode.Fixed(f.bytes.toLong)
    case v: KeyMode.Variable => wire.TrieKeyMode.Variable(v.maxBytes.toLong)
  }

  private def mode(m: KeyMode): wire.TrieKeyMode = WireProjection[KeyMode, wire.TrieKeyMode].wire(m)

  /** A width's own value stays native: the wire names the bound it breaks, never the caller's number. */
  given WireProjection[KeyReason, wire.TrieKeyReason] = {
    case KeyReason.FixedLength(bytes, actual)       => wire.TrieKeyReason.FixedLength(bytes.toLong, actual)
    case KeyReason.VariableLength(maxBytes, actual) => wire.TrieKeyReason.VariableLength(maxBytes.toLong, actual)
    case KeyReason.FixedWidth(_, maximum)           => wire.TrieKeyReason.FixedWidth(maximum.toLong)
    case KeyReason.VariableWidth(_, maximum)        => wire.TrieKeyReason.VariableWidth(maximum.toLong)
    case KeyReason.StoreMode(store, trie)           => wire.TrieKeyReason.StoreMode(mode(store), mode(trie))
  }

  given WireProjection[NodeReason, wire.TrieNodeReason] = { case NodeReason.BranchChildren => wire.TrieNodeReason.BranchChildren }

  given WireProjection[ProofReason, wire.TrieProofReason] = {
    case ProofReason.LeafEnd(bit, m)     => wire.TrieProofReason.LeafEnd(BigInt(bit), mode(m))
    case ProofReason.BranchChildren      => wire.TrieProofReason.BranchChildren
    case ProofReason.BranchValue(bit, m) => wire.TrieProofReason.BranchValue(BigInt(bit), mode(m))
    case ProofReason.BranchDepth(bit, m) => wire.TrieProofReason.BranchDepth(BigInt(bit), mode(m))
    case ProofReason.IncompleteListing   => wire.TrieProofReason.IncompleteListing
  }

  given WireProjection[RecordField, wire.TrieRecordField] = {
    case RecordField.StubHash    => wire.TrieRecordField.StubHash
    case RecordField.LeafValue   => wire.TrieRecordField.LeafValue
    case RecordField.BranchValue => wire.TrieRecordField.BranchValue
  }

  given WireProjection[DigestSubject, wire.TrieDigestSubject] = {
    case DigestSubject.Root => wire.TrieDigestSubject.Root
    case DigestSubject.Record(index, field) =>
      wire.TrieDigestSubject.Record(index.toLong, WireProjection[RecordField, wire.TrieRecordField].wire(field))
    case DigestSubject.ValueHash(index) => wire.TrieDigestSubject.ValueHash(index.toLong)
  }

  given WireProjection[Query, wire.TrieQuery] = {
    case Query.Key    => wire.TrieQuery.Key
    case Query.Prefix => wire.TrieQuery.Prefix
    case Query.Range  => wire.TrieQuery.Range
  }

  given WireProjection[EncodingReason, wire.TrieEncodingReason] = {
    case EncodingReason.Canonical(cause) => wire.TrieEncodingReason.Value(CanonicalWire.refusal(cause))
    case EncodingReason.Decode(cause)    => wire.TrieEncodingReason.Value(CanonicalWire.decodeFailure.wire(cause))
    case EncodingReason.InvalidDigest(subject, cause) =>
      wire.TrieEncodingReason.InvalidDigest(WireProjection[DigestSubject, wire.TrieDigestSubject].wire(subject), cause)
    case EncodingReason.ProofWeight(limit)         => wire.TrieEncodingReason.Value(CanonicalWire.overWeight(limit))
    case EncodingReason.SegmentLength(bits, bytes) => wire.TrieEncodingReason.SegmentLength(BigInt(bits), bytes)
    case EncodingReason.SegmentPadding             => wire.TrieEncodingReason.SegmentPadding
    case EncodingReason.NullEntryValue             => wire.TrieEncodingReason.NullEntryValue
    case EncodingReason.UnfinishedBranches         => wire.TrieEncodingReason.UnfinishedBranches
    case EncodingReason.TrailingRecords            => wire.TrieEncodingReason.TrailingRecords
    case EncodingReason.BranchChildren             => wire.TrieEncodingReason.BranchChildren
  }

  given WireProjection[TrieError, wire.TrieError] = {
    case InvalidKey(reason)               => wire.TrieError.InvalidKey(WireProjection[KeyReason, wire.TrieKeyReason].wire(reason))
    case MissingNode(hash)                => wire.TrieError.MissingNode(hash.toHex)
    case InvalidNode(reason)              => wire.TrieError.InvalidNode(WireProjection[NodeReason, wire.TrieNodeReason].wire(reason))
    case InvalidProof(reason)             => wire.TrieError.InvalidProof(WireProjection[ProofReason, wire.TrieProofReason].wire(reason))
    case RootMismatch(expected, computed) => wire.TrieError.RootMismatch(expected.toHex, computed.toHex)
    case Encoding(reason)                 => wire.TrieError.Encoding(WireProjection[EncodingReason, wire.TrieEncodingReason].wire(reason))
    case NotCovered(query)                => wire.TrieError.NotCovered(WireProjection[Query, wire.TrieQuery].wire(query))
    case TooLarge(limit)                  => wire.TrieError.TooLarge(limit)
  }

  /** A key, or a key mode, invalid for the mode's limits. */
  enum KeyReason {

    /** A key of `actual` bytes under `fixed(bytes)`. */
    case FixedLength(bytes: Int, actual: Long)

    /** A key of `actual` bytes under `variable(maxBytes)`. */
    case VariableLength(maxBytes: Int, actual: Long)

    /** `fixed(bytes)` outside `1..maximum`. */
    case FixedWidth(bytes: Int, maximum: Int)

    /** `variable(maxBytes)` outside `0..maximum`. */
    case VariableWidth(maxBytes: Int, maximum: Int)

    /** A trie restored into a store of another mode. */
    case StoreMode(store: KeyMode, trie: KeyMode)

    def message: String = this match {
      case FixedLength(bytes, actual)       => s"fixed($bytes) mode needs $bytes-byte keys, got $actual"
      case VariableLength(maxBytes, actual) => s"variable($maxBytes) mode allows at most $maxBytes bytes, got $actual"
      case FixedWidth(_, maximum)           => s"fixed key length must be 1..$maximum"
      case VariableWidth(_, maximum)        => s"variable key limit must be 0..$maximum"
      case StoreMode(store, trie)           => s"a $store store cannot hold a $trie trie"
    }
  }

  /** A node that breaks the branch invariant: no reference reader produces one (a corrupt store record is `StoreError`). */
  enum NodeReason {
    case BranchChildren

    def message: String = this match {
      case BranchChildren => "a branch needs two children, or one child and a value"
    }
  }

  /** A partial trie that breaks the mode's structural rules (docs/specs/trie.md §4 step 2). */
  enum ProofReason {

    /** A leaf ending at `bit` (saturated at `Long.MaxValue`), which is no key length of the mode. */
    case LeafEnd(bit: Long, mode: KeyMode)

    /** A branch with fewer than two children and no value, or no child at all. */
    case BranchChildren

    /** A branch value at `bit` (where its segment ends, saturated), where the mode holds none. */
    case BranchValue(bit: Long, mode: KeyMode)

    /** A branch at `bit` (where its segment ends, saturated), where the mode's keys have ended: no bit is left for a child. */
    case BranchDepth(bit: Long, mode: KeyMode)

    /** A trie's own full listing that reaches a stub: its nodes are inconsistent. */
    case IncompleteListing

    def message: String = this match {
      case LeafEnd(bit, mode)     => s"leaf ends at bit $bit, invalid for $mode"
      case BranchChildren         => "branch needs two children, or one child and a value"
      case BranchValue(bit, mode) => s"branch value at bit $bit is invalid for $mode"
      case BranchDepth(bit, mode) => s"branch at bit $bit exceeds $mode"
      case IncompleteListing      => "full listing must cover the trie"
    }
  }

  /** Which digest did not decode. */
  enum DigestSubject {

    /** The trusted root. */
    case Root

    /** A proof record's digest, by the record's pre-order index and which field holds it. */
    case Record(index: Int, field: RecordField)

    /** A caller's value hash, by its entry's index. */
    case ValueHash(index: Int)

    def label: String = this match {
      case Root                 => "root"
      case Record(index, field) => s"record $index's ${field.label}"
      case ValueHash(index)     => s"value hash $index"
    }
  }

  /** The digest field of a proof record. */
  enum RecordField(val label: String) {
    case StubHash extends RecordField("stub hash")
    case LeafValue extends RecordField("leaf value hash")
    case BranchValue extends RecordField("branch value hash")
  }

  /** Records, segments, digests or arguments that do not decode. */
  enum EncodingReason {

    /** A proof the generated codec cannot encode. */
    case Canonical(cause: CanonicalError)

    /** A proof the generated codec cannot decode. */
    case Decode(cause: DecodeFailure)

    /** A digest of the wrong length for the hash. */
    case InvalidDigest(subject: DigestSubject, cause: HashError)

    /** A proof heavier than `limit` (`ProofInput.MaxProofWeight`), refused before it is decoded or hashed. */
    case ProofWeight(limit: Long)

    /** A segment of `bits` bits in `bytes` bytes, other than `ceil(bits / 8)`. */
    case SegmentLength(bits: Long, bytes: Long)

    /** A segment whose padding bits are not zero. */
    case SegmentPadding

    /** A claimed `[key, value]` entry whose value is null. */
    case NullEntryValue

    /** Records that end inside a branch. */
    case UnfinishedBranches

    /** Records after the proof's root node is complete. */
    case TrailingRecords

    /** A branch record with fewer than two children and no value. */
    case BranchChildren

    def message: String = this match {
      case Canonical(cause)              => s"the proof does not encode: $cause"
      case Decode(cause)                 => cause.message
      case InvalidDigest(subject, cause) => s"${subject.label}: $cause"
      case ProofWeight(limit)            => s"the input weighs over $limit"
      case SegmentLength(bits, bytes)    => s"segment of $bits bits in $bytes bytes"
      case SegmentPadding                => "segment padding bits must be zero"
      case NullEntryValue                => "an entry is [key, value], with a value"
      case UnfinishedBranches            => "proof ended with unfinished branches"
      case TrailingRecords               => "trailing proof records"
      case BranchChildren                => "branch needs two children, or one child and a value"
    }
  }

  /** What a verified proof was asked that it does not reach. */
  enum Query(val label: String) {
    case Key extends Query("the key")
    case Prefix extends Query("the prefix")
    case Range extends Query("the range")
  }
}
