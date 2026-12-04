package xyz.kd5ujc.accumulators.versioned

import xyz.kd5ujc.accumulators.trie.TrieError
import xyz.kd5ujc.core.canonical.{CanonicalError, CanonicalWire, DecodeFailure, MagnitudeBits, Preview, WireProjection}
import xyz.kd5ujc.core.hash.HashError
import xyz.kd5ujc.models.codec_errors.StateKeyError
import xyz.kd5ujc.models.{proofs_errors => wire}
import xyz.kd5ujc.storage.StoreError

import scodec.bits.ByteVector

export xyz.kd5ujc.models.proofs_errors.{VersionKeyHex, VersionedTrieErrorKind, VtRootComponent, VtTopSlot}

/** Native failures retain structured causes; only the kind and documented protocol fields cross the wire. */
enum VersionedTrieError {
  case Key(error: StateKeyError)
  case InvalidVersion(reason: VersionRefusal)
  case Empty
  case VersionNotIncreasing(head: VersionKeyHex, next: VersionKeyHex)
  case VersionConflict(expected: Option[VersionKeyHex], actual: Option[VersionKeyHex])
  case CommitRewrite(version: VersionKeyHex)
  case NotRetained(version: VersionKeyHex)
  case UnknownVersion(version: VersionKeyHex)
  case RootMismatch(component: VtRootComponent, expected: Option[ByteVector], computed: Option[ByteVector])
  case NotCovered(query: ProofQuery)
  case Malformed(reason: MalformedReason)
  case TooLarge(subject: LimitSubject, limit: Long)
  case TooDeep(subject: LimitSubject, depth: Long, limit: Long)
  case Store(error: StoreError)
  case Trie(error: TrieError)

  def kind: VersionedTrieErrorKind = this match {
    case Key(_)                     => VersionedTrieErrorKind.Key
    case InvalidVersion(_)          => VersionedTrieErrorKind.InvalidVersion
    case Empty                      => VersionedTrieErrorKind.Empty
    case VersionNotIncreasing(_, _) => VersionedTrieErrorKind.VersionNotIncreasing
    case VersionConflict(_, _)      => VersionedTrieErrorKind.VersionConflict
    case CommitRewrite(_)           => VersionedTrieErrorKind.CommitRewrite
    case NotRetained(_)             => VersionedTrieErrorKind.NotRetained
    case UnknownVersion(_)          => VersionedTrieErrorKind.UnknownVersion
    case RootMismatch(_, _, _)      => VersionedTrieErrorKind.RootMismatch
    case NotCovered(_)              => VersionedTrieErrorKind.NotCovered
    case Malformed(_)               => VersionedTrieErrorKind.Malformed
    case TooLarge(_, _)             => VersionedTrieErrorKind.TooLarge
    case TooDeep(_, _, _)           => VersionedTrieErrorKind.TooDeep
    case Store(_)                   => VersionedTrieErrorKind.Store
    case Trie(_)                    => VersionedTrieErrorKind.Trie
  }
}

object VersionedTrieError {

  import VersionedTrieErrorWire.given

  /**
   * A mismatch holding detached, digest-width copies of the roots: a digest can be a view of a larger caller buffer, and
   * a refusal must not keep it reachable (docs/specs/conformance.md §8).
   */
  def rootMismatch(component: VtRootComponent, expected: Option[ByteVector], computed: Option[ByteVector]): VersionedTrieError =
    RootMismatch(component, expected.map(_.copy), computed.map(_.copy))

  /**
   * The family's wire view (proofs-errors.cddl), in the implicit scope of every use; its reasons' views are
   * [[VersionedTrieErrorWire]]'s, and a wrapped store or trie refusal projects whole through its own family's.
   */
  given WireProjection[VersionedTrieError, wire.VersionedTrieError] = {
    case VersionedTrieError.Key(error) => wire.VersionedTrieError.Key(error)
    case VersionedTrieError.InvalidVersion(reason) =>
      wire.VersionedTrieError.InvalidVersion(WireProjection[VersionRefusal, wire.VersionRefusal].wire(reason))
    case VersionedTrieError.Empty                             => wire.VersionedTrieError.Empty
    case VersionedTrieError.VersionNotIncreasing(head, next)  => wire.VersionedTrieError.VersionNotIncreasing(head, next)
    case VersionedTrieError.VersionConflict(expected, actual) => wire.VersionedTrieError.VersionConflict(expected, actual)
    case VersionedTrieError.CommitRewrite(version)            => wire.VersionedTrieError.CommitRewrite(version)
    case VersionedTrieError.NotRetained(version)              => wire.VersionedTrieError.NotRetained(version)
    case VersionedTrieError.UnknownVersion(version)           => wire.VersionedTrieError.UnknownVersion(version)
    case VersionedTrieError.RootMismatch(component, expected, computed) =>
      wire.VersionedTrieError.RootMismatch(component, expected.map(VersionedTrieErrorWire.trustedRoot), computed.map(_.toHex))
    case VersionedTrieError.NotCovered(query) =>
      wire.VersionedTrieError.NotCovered(WireProjection[ProofQuery, wire.VtProofQuery].wire(query))
    case VersionedTrieError.Malformed(reason) =>
      wire.VersionedTrieError.Malformed(WireProjection[MalformedReason, wire.VtMalformedReason].wire(reason))
    case VersionedTrieError.TooLarge(subject, limit) =>
      wire.VersionedTrieError.TooLarge(WireProjection[LimitSubject, wire.VtLimitSubject].wire(subject), limit)
    case VersionedTrieError.TooDeep(subject, depth, limit) =>
      wire.VersionedTrieError.TooDeep(WireProjection[LimitSubject, wire.VtLimitSubject].wire(subject), depth, limit)
    case VersionedTrieError.Store(error) =>
      wire.VersionedTrieError.Store(WireProjection[StoreError, xyz.kd5ujc.models.store_errors.StoreError].wire(error))
    case VersionedTrieError.Trie(error) => wire.VersionedTrieError.Trie(WireProjection[TrieError, wire.TrieError].wire(error))
  }
}

enum VersionKeyFormat { case Configured, UnsignedLong, Bytes }

enum VersionRefusal {
  case Width(format: VersionKeyFormat, actual: Int, maximum: Int)
  case EncodedWidth(expected: Int, actual: Long)
  case ValueRange(value: Long, maximum: Long)
  case EncodedRange(bytes: ByteVector, maximum: Long)

  def message: String = this match {
    case Width(VersionKeyFormat.Configured, actual, maximum)   => s"a version key's width must be 1..$maximum, not $actual"
    case Width(VersionKeyFormat.UnsignedLong, actual, maximum) => s"a Long version key is 1..$maximum bytes, not $actual"
    case Width(VersionKeyFormat.Bytes, actual, maximum)        => s"a bytes version key is 1..$maximum bytes, not $actual"
    case EncodedWidth(expected, actual)                        => s"a version key is $expected bytes, got $actual"
    case ValueRange(value, maximum)                            => s"version $value is outside 0..$maximum"
    case EncodedRange(bytes, maximum)                          => s"version ${bytes.toHex} exceeds $maximum"
  }
}

enum ProofPart {
  case Top, State, History
  def label: String = this match {
    case Top     => "top"
    case State   => "state"
    case History => "history"
  }
}

enum ProofQuery {
  case Key(key: Preview)
  case Namespace(namespace: Preview)
  case StateRange(from: Preview, until: Option[Preview])
  case TopSlot(slot: VtTopSlot)
  case Version(key: ByteVector)
  case HistoryFromHead
  case Versions(from: ByteVector, until: Option[ByteVector])
  case HistoryThrough(version: ByteVector)

  def message: String = this match {
    case Key(key)                => s"key ${key.short}"
    case Namespace(namespace)    => s"namespace ${namespace.short}"
    case StateRange(from, until) => s"range [${from.short}, ${until.fold("")(_.short)})"
    case TopSlot(slot)           => s"top slot ${slot.wire}"
    case Version(key)            => s"version ${key.toHex}"
    case HistoryFromHead         => "history from the head version up"
    case Versions(from, until)   => s"versions [${from.toHex}, ${until.fold("")(_.toHex)})"
    case HistoryThrough(version) => s"history up to ${version.toHex}"
  }
}

enum LimitSubject {
  case Proof, Delta, SnapshotChunk, ValueCommitment
  case StateValue(key: Preview)

  /**
   * A snapshot chunk that would take a reader's total over its budget (§7): the limit is the budget's, and `reached`
   * the exact total the chunk would reach. Only the limit crosses the wire.
   */
  case SnapshotTotal(resource: SnapshotResource, reached: Long)

  def message: String = this match {
    case Proof                      => "the proof"
    case Delta                      => "the delta"
    case SnapshotChunk              => "a snapshot chunk"
    case ValueCommitment            => "the value's commitment"
    case StateValue(key)            => s"the value of ${key.short}"
    case SnapshotTotal(resource, _) => resource.message
  }
}

enum SnapshotPart {
  case State, History
  def label: String = this match {
    case State   => "state"
    case History => "history"
  }
}

/** What a snapshot reader's budget limits (docs/specs/versioned-trie.md §7). */
enum SnapshotResource {

  /** State entries plus history entries. */
  case Items

  /** Each state entry's key and canonical CBOR value, plus each history entry's version key and state root. */
  case Bytes

  def message: String = this match {
    case Items => "a snapshot's items"
    case Bytes => "a snapshot's bytes"
  }
}

enum SnapshotRefusal {
  case UntrustedHead, MissingInitialHead, RepeatedHead, AfterHeadVersion, StateAfterHistory, WrongHeadStateRoot, IncompleteHistory
  case ChunkSize(part: SnapshotPart, actual: Int, maximum: Int)
  case NullValue(key: Preview)
  case KeysOutOfOrder(previous: Preview, next: Preview)
  case VersionsOutOfOrder(previous: ByteVector, next: ByteVector)
  case VersionAfterHead(version: ByteVector)

  def message: String = this match {
    case UntrustedHead                      => "its head is not the trusted head"
    case MissingInitialHead                 => "it starts with its head"
    case RepeatedHead                       => "it has one head"
    case AfterHeadVersion                   => "nothing follows the head version"
    case StateAfterHistory                  => "state entries precede the history"
    case WrongHeadStateRoot                 => "the head version has another state root"
    case IncompleteHistory                  => "it ends before the head version"
    case ChunkSize(part, actual, maximum)   => s"a ${part.label} chunk holds 1..$maximum items, not $actual"
    case NullValue(key)                     => s"${key.short} is null"
    case KeysOutOfOrder(previous, next)     => s"key ${next.short} does not follow ${previous.short}"
    case VersionsOutOfOrder(previous, next) => s"version ${next.toHex} does not follow ${previous.toHex}"
    case VersionAfterHead(version)          => s"version ${version.toHex} is after the head"
  }
}

enum DigestSubject { case Encoded, Root, StateRoot }

enum MalformedReason {
  case Canonical(cause: CanonicalError)
  case Decode(cause: DecodeFailure)
  case Digest(cause: HashError, subject: DigestSubject = DigestSubject.Encoded)
  case ProofWeight(limit: Long)
  case MissingProof(part: ProofPart)
  case WrongTopSlot(slot: VtTopSlot)
  case MissingVersion, InvalidHeadHistory, HistoricalProofForCurrent, MissingAsOfStateRoot, WriteRemoveOverlap, DuplicateWrite
  case VersionMismatch(actual: ByteVector, expected: ByteVector)
  case WrongHistoricalStateRoot(version: ByteVector)
  case CommittedVersionClaimedAbsent(version: ByteVector)
  case AbsentVersionClaimedPresent(version: ByteVector)
  case AnswerAfterTarget(answer: ByteVector, target: ByteVector)
  case WrongAsOfHistory(target: ByteVector)
  case NullUpsert(key: Preview)
  case Snapshot(cause: SnapshotRefusal)

  def message: String = this match {
    case Canonical(cause)                       => cause.toString
    case Decode(cause)                          => cause.toString
    case Digest(cause, DigestSubject.Encoded)   => cause.toString
    case Digest(cause, DigestSubject.Root)      => s"root: $cause"
    case Digest(cause, DigestSubject.StateRoot) => s"a state root: $cause"
    case ProofWeight(limit)                     => s"the input weighs over $limit"
    case MissingProof(part)                     => s"the proof has no ${part.label} proof"
    case WrongTopSlot(slot)                     => s"top slot ${slot.wire} does not hold the head's value"
    case MissingVersion                         => "the proof names no version"
    case InvalidHeadHistory                     => "the history trie does not end at the head version with the head's state root"
    case HistoricalProofForCurrent              => "a historical proof is not about the current state"
    case MissingAsOfStateRoot                   => "an as-of answer names its state root"
    case WriteRemoveOverlap                     => "a key is both written and removed"
    case DuplicateWrite                         => "a key is written twice"
    case VersionMismatch(actual, expected)      => s"the proof is about version ${actual.toHex}, not ${expected.toHex}"
    case WrongHistoricalStateRoot(version)      => s"history holds another state root for ${version.toHex}"
    case CommittedVersionClaimedAbsent(version) => s"version ${version.toHex} is committed; the proof claims it is not"
    case AbsentVersionClaimedPresent(version)   => s"version ${version.toHex} is not committed; the proof claims a state"
    case AnswerAfterTarget(answer, target)      => s"the answer ${answer.toHex} is after ${target.toHex}"
    case WrongAsOfHistory(target)               => s"the history up to ${target.toHex} is not the claimed answer"
    case NullUpsert(key)                        => s"${key.short} is upserted as null"
    case Snapshot(cause)                        => s"snapshot: ${cause.message}"
  }
}

/**
 * The wire views of the versioned trie's family and its typed reasons (proofs-errors.cddl). Each is one exhaustive
 * match, so a native case added here does not compile until it projects. A caller's version is named by its sign and
 * bit length, never its digits; a width refusal by the bound it breaks; a version key and a root by their hex; a
 * decoder's refusal, the weight cap's included, as the `Value` it is on the wire; and a wrapped store or trie refusal
 * whole, through its own family's projection.
 */
object VersionedTrieErrorWire {

  given WireProjection[VersionKeyFormat, wire.VersionKeyFormat] = {
    case VersionKeyFormat.Configured   => wire.VersionKeyFormat.Configured
    case VersionKeyFormat.UnsignedLong => wire.VersionKeyFormat.UnsignedLong
    case VersionKeyFormat.Bytes        => wire.VersionKeyFormat.Bytes
  }

  given WireProjection[VersionRefusal, wire.VersionRefusal] = {
    case VersionRefusal.Width(format, _, maximum) =>
      wire.VersionRefusal.Width(WireProjection[VersionKeyFormat, wire.VersionKeyFormat].wire(format), maximum.toLong)
    case VersionRefusal.EncodedWidth(expected, actual) => wire.VersionRefusal.EncodedWidth(expected.toLong, actual)
    case VersionRefusal.ValueRange(value, maximum) =>
      wire.VersionRefusal.ValueRange(value < 0, MagnitudeBits.of(value).toLong, BigInt(maximum))
    case VersionRefusal.EncodedRange(bytes, maximum) =>
      wire.VersionRefusal.EncodedRange(BigInt(1, bytes.toArray).bitLength.toLong, BigInt(maximum))
  }

  given WireProjection[ProofPart, wire.VtProofPart] = {
    case ProofPart.Top     => wire.VtProofPart.Top
    case ProofPart.State   => wire.VtProofPart.State
    case ProofPart.History => wire.VtProofPart.History
  }

  given WireProjection[ProofQuery, wire.VtProofQuery] = {
    case ProofQuery.Key(key)                => wire.VtProofQuery.Key(key)
    case ProofQuery.Namespace(namespace)    => wire.VtProofQuery.Namespace(namespace)
    case ProofQuery.StateRange(from, until) => wire.VtProofQuery.StateRange(from, until)
    case ProofQuery.TopSlot(slot)           => wire.VtProofQuery.TopSlot(slot)
    case ProofQuery.Version(key)            => wire.VtProofQuery.Version(versionHex(key))
    case ProofQuery.HistoryFromHead         => wire.VtProofQuery.HistoryFromHead
    case ProofQuery.Versions(from, until)   => wire.VtProofQuery.Versions(versionHex(from), until.map(versionHex))
    case ProofQuery.HistoryThrough(version) => wire.VtProofQuery.HistoryThrough(versionHex(version))
  }

  given WireProjection[SnapshotResource, wire.VtSnapshotResource] = {
    case SnapshotResource.Items => wire.VtSnapshotResource.Items
    case SnapshotResource.Bytes => wire.VtSnapshotResource.Bytes
  }

  /** A snapshot total's `reached` stays native: only the budget's limit and the resource cross the wire. */
  given WireProjection[LimitSubject, wire.VtLimitSubject] = {
    case LimitSubject.Proof           => wire.VtLimitSubject.Proof
    case LimitSubject.Delta           => wire.VtLimitSubject.Delta
    case LimitSubject.SnapshotChunk   => wire.VtLimitSubject.SnapshotChunk
    case LimitSubject.ValueCommitment => wire.VtLimitSubject.ValueCommitment
    case LimitSubject.StateValue(key) => wire.VtLimitSubject.StateValue(key)
    case LimitSubject.SnapshotTotal(resource, _) =>
      wire.VtLimitSubject.SnapshotTotal(WireProjection[SnapshotResource, wire.VtSnapshotResource].wire(resource))
  }

  given WireProjection[SnapshotPart, wire.VtSnapshotPart] = {
    case SnapshotPart.State   => wire.VtSnapshotPart.State
    case SnapshotPart.History => wire.VtSnapshotPart.History
  }

  given WireProjection[SnapshotRefusal, wire.VtSnapshotRefusal] = {
    case SnapshotRefusal.UntrustedHead      => wire.VtSnapshotRefusal.UntrustedHead
    case SnapshotRefusal.MissingInitialHead => wire.VtSnapshotRefusal.MissingInitialHead
    case SnapshotRefusal.RepeatedHead       => wire.VtSnapshotRefusal.RepeatedHead
    case SnapshotRefusal.AfterHeadVersion   => wire.VtSnapshotRefusal.AfterHeadVersion
    case SnapshotRefusal.StateAfterHistory  => wire.VtSnapshotRefusal.StateAfterHistory
    case SnapshotRefusal.WrongHeadStateRoot => wire.VtSnapshotRefusal.WrongHeadStateRoot
    case SnapshotRefusal.IncompleteHistory  => wire.VtSnapshotRefusal.IncompleteHistory
    case SnapshotRefusal.ChunkSize(part, actual, maximum) =>
      wire.VtSnapshotRefusal.ChunkSize(WireProjection[SnapshotPart, wire.VtSnapshotPart].wire(part), actual.toLong, maximum.toLong)
    case SnapshotRefusal.NullValue(key)                 => wire.VtSnapshotRefusal.NullValue(key)
    case SnapshotRefusal.KeysOutOfOrder(previous, next) => wire.VtSnapshotRefusal.KeysOutOfOrder(previous, next)
    case SnapshotRefusal.VersionsOutOfOrder(previous, next) =>
      wire.VtSnapshotRefusal.VersionsOutOfOrder(versionHex(previous), versionHex(next))
    case SnapshotRefusal.VersionAfterHead(version) => wire.VtSnapshotRefusal.VersionAfterHead(versionHex(version))
  }

  given WireProjection[DigestSubject, wire.VtDigestSubject] = {
    case DigestSubject.Encoded   => wire.VtDigestSubject.Encoded
    case DigestSubject.Root      => wire.VtDigestSubject.Root
    case DigestSubject.StateRoot => wire.VtDigestSubject.StateRoot
  }

  /** A root as a refusal names it: a version's roots are digests of the trie's hash, so always by their hex. */
  def trustedRoot(root: ByteVector): wire.TrustedRoot = wire.TrustedRoot.Digest(root.toHex)

  given WireProjection[MalformedReason, wire.VtMalformedReason] = {
    case MalformedReason.Canonical(cause) => wire.VtMalformedReason.Value(CanonicalWire.refusal(cause))
    case MalformedReason.Decode(cause)    => wire.VtMalformedReason.Value(CanonicalWire.decodeFailure.wire(cause))
    case MalformedReason.Digest(cause, subject) =>
      wire.VtMalformedReason.InvalidDigest(WireProjection[DigestSubject, wire.VtDigestSubject].wire(subject), cause)
    case MalformedReason.ProofWeight(limit) => wire.VtMalformedReason.Value(CanonicalWire.overWeight(limit))
    case MalformedReason.MissingProof(part) => wire.VtMalformedReason.MissingProof(WireProjection[ProofPart, wire.VtProofPart].wire(part))
    case MalformedReason.WrongTopSlot(slot) => wire.VtMalformedReason.WrongTopSlot(slot)
    case MalformedReason.MissingVersion     => wire.VtMalformedReason.MissingVersion
    case MalformedReason.InvalidHeadHistory => wire.VtMalformedReason.InvalidHeadHistory
    case MalformedReason.HistoricalProofForCurrent => wire.VtMalformedReason.HistoricalProofForCurrent
    case MalformedReason.MissingAsOfStateRoot      => wire.VtMalformedReason.MissingAsOfStateRoot
    case MalformedReason.WriteRemoveOverlap        => wire.VtMalformedReason.WriteRemoveOverlap
    case MalformedReason.DuplicateWrite            => wire.VtMalformedReason.DuplicateWrite
    case MalformedReason.VersionMismatch(actual, expected) =>
      wire.VtMalformedReason.VersionMismatch(versionHex(actual), versionHex(expected))
    case MalformedReason.WrongHistoricalStateRoot(version)      => wire.VtMalformedReason.WrongHistoricalStateRoot(versionHex(version))
    case MalformedReason.CommittedVersionClaimedAbsent(version) => wire.VtMalformedReason.CommittedVersionClaimedAbsent(versionHex(version))
    case MalformedReason.AbsentVersionClaimedPresent(version)   => wire.VtMalformedReason.AbsentVersionClaimedPresent(versionHex(version))
    case MalformedReason.AnswerAfterTarget(answer, target) =>
      wire.VtMalformedReason.AnswerAfterTarget(versionHex(answer), versionHex(target))
    case MalformedReason.WrongAsOfHistory(target) => wire.VtMalformedReason.WrongAsOfHistory(versionHex(target))
    case MalformedReason.NullUpsert(key)          => wire.VtMalformedReason.NullUpsert(key)
    case MalformedReason.Snapshot(cause) =>
      wire.VtMalformedReason.Snapshot(WireProjection[SnapshotRefusal, wire.VtSnapshotRefusal].wire(cause))
  }
}

/** Full hexadecimal of an already width-checked version key. */
def versionHex(key: ByteVector): VersionKeyHex = key.toHex

def fromTrie(e: TrieError): VersionedTrieError = e match {
  case TrieError.TooLarge(limit) => VersionedTrieError.TooLarge(LimitSubject.Proof, limit)
  case other                     => VersionedTrieError.Trie(other)
}
