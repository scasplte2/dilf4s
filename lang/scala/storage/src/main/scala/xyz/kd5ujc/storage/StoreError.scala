package xyz.kd5ujc.storage

import java.nio.file.Path

import xyz.kd5ujc.core.canonical.{CanonicalError, CanonicalWire, Cbor, DecodeFailure, Preview, WireProjection}
import xyz.kd5ujc.core.hash.HashError
import xyz.kd5ujc.models.codec_errors.StateKeyError
import xyz.kd5ujc.models.{store_errors => wire}

import scodec.bits.ByteVector

export xyz.kd5ujc.models.store_errors.StoreErrorKind

enum StoreError {
  case Encoding(context: StoreContext, reason: EncodingReason)
  case NotFound(keyBytes: Long, prefix: Preview)
  case VersionConflict(expected: Long, actual: Long)
  case UnknownVersion(requested: Long, latest: Long)
  case Pruned(requested: Long, floor: Long)
  case Backend(operation: BackendOperation, cause: Throwable)
  case Corrupt(reason: CorruptionReason)

  /** A backend refused to open with a setting it cannot honour. */
  case InvalidConfig(reason: ConfigReason)

  def kind: StoreErrorKind = this match {
    case Encoding(_, _)        => StoreErrorKind.Encoding
    case NotFound(_, _)        => StoreErrorKind.NotFound
    case VersionConflict(_, _) => StoreErrorKind.VersionConflict
    case UnknownVersion(_, _)  => StoreErrorKind.UnknownVersion
    case Pruned(_, _)          => StoreErrorKind.Pruned
    case Backend(_, _)         => StoreErrorKind.Backend
    case Corrupt(_)            => StoreErrorKind.Corrupt
    case InvalidConfig(_)      => StoreErrorKind.InvalidConfig
  }
}

object StoreError {

  import StoreWire.given

  /**
   * The family's wire view (store-errors.cddl), in the implicit scope of every use; its reasons' views are
   * [[StoreWire]]'s. An open's path and a backend's own failure stay native.
   */
  given WireProjection[StoreError, wire.StoreError] = {
    case StoreError.Encoding(context, reason) =>
      wire.StoreError.Encoding(
        WireProjection[StoreContext, wire.StoreContext].wire(context),
        WireProjection[EncodingReason, wire.StoreEncodingReason].wire(reason)
      )
    case StoreError.NotFound(keyBytes, prefix)        => wire.StoreError.NotFound(keyBytes, prefix)
    case StoreError.VersionConflict(expected, actual) => wire.StoreError.VersionConflict(expected, actual)
    case StoreError.UnknownVersion(requested, latest) => wire.StoreError.UnknownVersion(requested, latest)
    case StoreError.Pruned(requested, floor)          => wire.StoreError.Pruned(requested, floor)
    case StoreError.Backend(operation, _) =>
      wire.StoreError.Backend(WireProjection[BackendOperation, wire.StoreBackendOperation].wire(operation))
    case StoreError.Corrupt(reason) => wire.StoreError.Corrupt(WireProjection[CorruptionReason, wire.StoreCorruptionReason].wire(reason))
    case StoreError.InvalidConfig(reason) =>
      wire.StoreError.InvalidConfig(WireProjection[ConfigReason, wire.StoreConfigReason].wire(reason))
  }
}

enum StoreContext {
  case Key, Value, Namespace, StateKey, VersionRecord, TrieNode, MerkleLogState

  def label: String = this match {
    case Key            => "key"
    case Value          => "value"
    case Namespace      => "namespace"
    case StateKey       => "state key"
    case VersionRecord  => "record"
    case TrieNode       => "node record"
    case MerkleLogState => "Merkle log state"
  }
}

enum EncodingReason {
  case FixedWidth(expected: Long, actual: Long)
  case InvalidUtf8, UnterminatedComponent, InvalidEscape
  case Canonical(cause: CanonicalError)
  case Decode(cause: DecodeFailure)
  case Hash(cause: HashError)
  case EncodedSize(cause: Cbor.TooLarge)
  case StateKey(cause: StateKeyError)
  case NamespaceCharacters(actual: Int, maximum: Int)
  case NamespaceBytes(name: Preview, minimum: Int, maximum: Int)

  def message: String = this match {
    case FixedWidth(expected, actual)           => s"expected $expected bytes, got $actual"
    case InvalidUtf8                            => "invalid UTF-8"
    case UnterminatedComponent                  => "unterminated component"
    case InvalidEscape                          => "invalid escape"
    case Canonical(cause)                       => cause.toString
    case Decode(cause)                          => cause.message
    case Hash(cause)                            => cause.toString
    case EncodedSize(cause)                     => s"its encoding is over ${cause.limit} bytes"
    case StateKey(cause)                        => cause.toString
    case NamespaceCharacters(actual, maximum)   => s"$actual characters, more than $maximum UTF-8 bytes"
    case NamespaceBytes(name, minimum, maximum) => s"$name must be $minimum..$maximum UTF-8 bytes"
  }
}

enum StoredRecord {
  case Version, TrieState, VersionIndex

  def label: String = this match {
    case Version      => "version record"
    case TrieState    => "trie state"
    case VersionIndex => "version index record"
  }
}

enum CorruptionReason {
  case Width(record: StoredRecord, actual: Long, expected: Long)
  case VersionRecordCount(actual: Int, expected: Int)
  case Canonical(context: StoreContext, cause: CanonicalError)
  case Decode(context: StoreContext, cause: DecodeFailure)
  case Hash(cause: HashError)
  case TrieBranchInvariant
  case NodeHashMismatch(expected: ByteVector, computed: ByteVector)
  case MissingPerfectNode(level: Int, index: Long)
  case SequenceRecordTooShort(actual: Long, minimum: Long)
  case MissingSequenceEntry(sequence: Long)
  case MissingHead(sequence: Long)
  case StoresOutOfStep(state: Long, history: Long, values: Long)
  case IndexOutOfStep(sequence: Long, currentPresent: Boolean, nextPresent: Boolean)

  def message: String = this match {
    case Width(record, actual, _)                => s"${record.label} has $actual bytes"
    case VersionRecordCount(actual, expected)    => s"expected $expected version records, got $actual"
    case Canonical(context, cause)               => s"${context.label}: $cause"
    case Decode(context, cause)                  => s"${context.label}: ${cause.message}"
    case Hash(cause)                             => cause.toString
    case TrieBranchInvariant                     => "node violates the branch invariant"
    case NodeHashMismatch(expected, computed)    => s"node ${expected.toHex} hashes to ${computed.toHex}"
    case MissingPerfectNode(level, index)        => s"missing perfect node ($level, $index)"
    case SequenceRecordTooShort(_, _)            => "sequence index record"
    case MissingSequenceEntry(sequence)          => s"no index entry for sequence $sequence"
    case MissingHead(sequence)                   => s"no head at sequence $sequence"
    case StoresOutOfStep(state, history, values) => s"stores out of step: state $state, history $history, values $values"
    case IndexOutOfStep(sequence, _, _)          => s"version index out of step at sequence $sequence"
  }
}

/** A backend setting outside the range it works in, with the value given and the least one allowed. */
enum ConfigReason {
  case ScanChunkSize(actual: Int, minimum: Int)
  case BlockCacheBytes(actual: Long, minimum: Long)

  def setting: String = this match {
    case ScanChunkSize(_, _)   => "scanChunkSize"
    case BlockCacheBytes(_, _) => "blockCacheBytes"
  }

  def message: String = this match {
    case ScanChunkSize(actual, minimum)   => s"$actual is below the minimum $minimum"
    case BlockCacheBytes(actual, minimum) => s"$actual is below the minimum $minimum"
  }
}

enum BackendOperation {
  case LoadLibrary, Compact, Get, MultiGet, BatchPut, BatchDelete, Write, Seek, Iterate, Status
  case Open(path: Path)

  def label: String = this match {
    case LoadLibrary => "load library"
    case Open(path)  => s"open $path"
    case Compact     => "compact"
    case Get         => "get"
    case MultiGet    => "multiGet"
    case BatchPut    => "batch put"
    case BatchDelete => "batch delete"
    case Write       => "write"
    case Seek        => "seek"
    case Iterate     => "iterate"
    case Status      => "status"
  }
}

/**
 * The wire views of the store's family and its typed reasons (store-errors.cddl). Each is one exhaustive match, so a
 * native case added here does not compile until it projects. An open's path and a backend's own failure stay native; a
 * decoder's refusal, and a canonical one, is the `Value` it is on the wire, and a digest is named by its hex.
 */
object StoreWire {

  given WireProjection[StoreContext, wire.StoreContext] = {
    case StoreContext.Key            => wire.StoreContext.Key
    case StoreContext.Value          => wire.StoreContext.Value
    case StoreContext.Namespace      => wire.StoreContext.Namespace
    case StoreContext.StateKey       => wire.StoreContext.StateKey
    case StoreContext.VersionRecord  => wire.StoreContext.VersionRecord
    case StoreContext.TrieNode       => wire.StoreContext.TrieNode
    case StoreContext.MerkleLogState => wire.StoreContext.MerkleLogState
  }

  given WireProjection[BackendOperation, wire.StoreBackendOperation] = {
    case BackendOperation.LoadLibrary => wire.StoreBackendOperation.LoadLibrary
    case BackendOperation.Open(_)     => wire.StoreBackendOperation.Open
    case BackendOperation.Compact     => wire.StoreBackendOperation.Compact
    case BackendOperation.Get         => wire.StoreBackendOperation.Get
    case BackendOperation.MultiGet    => wire.StoreBackendOperation.MultiGet
    case BackendOperation.BatchPut    => wire.StoreBackendOperation.BatchPut
    case BackendOperation.BatchDelete => wire.StoreBackendOperation.BatchDelete
    case BackendOperation.Write       => wire.StoreBackendOperation.Write
    case BackendOperation.Seek        => wire.StoreBackendOperation.Seek
    case BackendOperation.Iterate     => wire.StoreBackendOperation.Iterate
    case BackendOperation.Status      => wire.StoreBackendOperation.Status
  }

  given WireProjection[StoredRecord, wire.StoreRecord] = {
    case StoredRecord.Version      => wire.StoreRecord.Version
    case StoredRecord.TrieState    => wire.StoreRecord.TrieState
    case StoredRecord.VersionIndex => wire.StoreRecord.VersionIndex
  }

  given WireProjection[ConfigReason, wire.StoreConfigReason] = {
    case ConfigReason.ScanChunkSize(actual, minimum)   => wire.StoreConfigReason.ScanChunkSize(actual, minimum)
    case ConfigReason.BlockCacheBytes(actual, minimum) => wire.StoreConfigReason.BlockCacheBytes(actual, minimum)
  }

  given WireProjection[EncodingReason, wire.StoreEncodingReason] = {
    case EncodingReason.FixedWidth(expected, actual)         => wire.StoreEncodingReason.FixedWidth(expected, actual)
    case EncodingReason.InvalidUtf8                          => wire.StoreEncodingReason.InvalidUtf8
    case EncodingReason.UnterminatedComponent                => wire.StoreEncodingReason.UnterminatedComponent
    case EncodingReason.InvalidEscape                        => wire.StoreEncodingReason.InvalidEscape
    case EncodingReason.Canonical(cause)                     => wire.StoreEncodingReason.Value(CanonicalWire.refusal(cause))
    case EncodingReason.Decode(cause)                        => wire.StoreEncodingReason.Value(CanonicalWire.decodeFailure.wire(cause))
    case EncodingReason.Hash(cause)                          => wire.StoreEncodingReason.Hash(cause)
    case EncodingReason.EncodedSize(cause)                   => wire.StoreEncodingReason.EncodedSize(cause.limit)
    case EncodingReason.StateKey(cause)                      => wire.StoreEncodingReason.StateKey(cause)
    case EncodingReason.NamespaceCharacters(actual, maximum) => wire.StoreEncodingReason.NamespaceCharacters(actual.toLong, maximum.toLong)
    case EncodingReason.NamespaceBytes(name, minimum, maximum) =>
      wire.StoreEncodingReason.NamespaceBytes(name, minimum.toLong, maximum.toLong)
  }

  given WireProjection[CorruptionReason, wire.StoreCorruptionReason] = {
    case CorruptionReason.Width(record, actual, expected) =>
      wire.StoreCorruptionReason.Width(WireProjection[StoredRecord, wire.StoreRecord].wire(record), actual, expected)
    case CorruptionReason.VersionRecordCount(actual, expected) =>
      wire.StoreCorruptionReason.VersionRecordCount(actual.toLong, expected.toLong)
    case CorruptionReason.Canonical(context, cause) =>
      wire.StoreCorruptionReason.Value(WireProjection[StoreContext, wire.StoreContext].wire(context), CanonicalWire.refusal(cause))
    case CorruptionReason.Decode(context, cause) =>
      wire.StoreCorruptionReason
        .Value(WireProjection[StoreContext, wire.StoreContext].wire(context), CanonicalWire.decodeFailure.wire(cause))
    case CorruptionReason.Hash(cause)         => wire.StoreCorruptionReason.Hash(cause)
    case CorruptionReason.TrieBranchInvariant => wire.StoreCorruptionReason.TrieBranchInvariant
    case CorruptionReason.NodeHashMismatch(expected, computed) =>
      wire.StoreCorruptionReason.NodeHashMismatch(expected.toHex, computed.toHex)
    case CorruptionReason.MissingPerfectNode(level, index)        => wire.StoreCorruptionReason.MissingPerfectNode(level.toLong, index)
    case CorruptionReason.SequenceRecordTooShort(actual, minimum) => wire.StoreCorruptionReason.SequenceRecordTooShort(actual, minimum)
    case CorruptionReason.MissingSequenceEntry(sequence)          => wire.StoreCorruptionReason.MissingSequenceEntry(sequence)
    case CorruptionReason.MissingHead(sequence)                   => wire.StoreCorruptionReason.MissingHead(sequence)
    case CorruptionReason.StoresOutOfStep(state, history, values) => wire.StoreCorruptionReason.StoresOutOfStep(state, history, values)
    case CorruptionReason.IndexOutOfStep(sequence, currentPresent, nextPresent) =>
      wire.StoreCorruptionReason.IndexOutOfStep(sequence, currentPresent, nextPresent)
  }
}

/** A missing key is represented by its byte length and the hex of at most its first 16 bytes. */
def notFound(key: ByteVector): StoreError = StoreError.NotFound(key.size, Preview.of(key.take(16).toHex))
