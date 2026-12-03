package xyz.kd5ujc.dilf4s.internal

import xyz.kd5ujc.accumulators.trie.TrieError
import xyz.kd5ujc.accumulators.versioned._
import xyz.kd5ujc.core.canonical.{CanonicalError, DecodeFailure, DecodeReason, Preview}
import xyz.kd5ujc.core.hash.{HashAlgorithm, HashError}
import xyz.kd5ujc.dilf4s.Hashing.Algorithm
import xyz.kd5ujc.dilf4s.error.{
  CanonicalError => JCanonical,
  DecodeFailure => JDecodeFailure,
  DecodeReason => JDecodeReason,
  HashError => JHash,
  Preview => JPreview,
  StateKeyError => JStateKey,
  StoreError => JStoreError,
  TrieError => JTrie,
  VersionedTrieError => JVersioned,
  _
}
import xyz.kd5ujc.models.codec_errors.StateKeyError
import xyz.kd5ujc.storage.StoreError

import scodec.bits.ByteVector
import weaver.SimpleIOSuite

/** The Java records mirror the native versioned-trie errors' typed reasons case for case; only `message()` renders them. */
object VersionedTrieErrorAdapterSuite extends SimpleIOSuite {

  private def preview(s: String): JPreview = new JPreview(s, s.length.toLong, false)
  private val short = HashError.InvalidLength(HashAlgorithm.Sha256, 32L, 31L)
  private val jshort = new JHash.InvalidLength(Algorithm.SHA_256, 32L, 31L)

  pureTest("every versioned trie case maps to its exact Java record, versions and roots as hex") {
    val cases: Vector[(VersionedTrieError, JVersioned)] = Vector(
      VersionedTrieError.Key(StateKeyError.Empty) -> new JVersioned.Key(new JStateKey.Empty()),
      VersionedTrieError.InvalidVersion(VersionRefusal.ValueRange(256L, 255L)) ->
      new JVersioned.InvalidVersion(new JVersioned.VersionRefusal.ValueRange(256L, 255L)),
      VersionedTrieError.Empty                            -> new JVersioned.Empty(),
      VersionedTrieError.VersionNotIncreasing("02", "01") -> new JVersioned.VersionNotIncreasing("02", "01"),
      VersionedTrieError.VersionConflict(Some("01"), None) ->
      new JVersioned.VersionConflict(java.util.Optional.of("01"), java.util.Optional.empty()),
      VersionedTrieError.CommitRewrite("01")  -> new JVersioned.CommitRewrite("01"),
      VersionedTrieError.NotRetained("01")    -> new JVersioned.NotRetained("01"),
      VersionedTrieError.UnknownVersion("ff") -> new JVersioned.UnknownVersion("ff"),
      VersionedTrieError.RootMismatch(VtRootComponent.Parent, None, Some(ByteVector(0xab))) ->
      new JVersioned.RootMismatch(RootComponent.PARENT, java.util.Optional.empty(), java.util.Optional.of("ab")),
      VersionedTrieError.NotCovered(ProofQuery.HistoryFromHead) -> new JVersioned.NotCovered(new JVersioned.ProofQuery.HistoryFromHead()),
      VersionedTrieError.Malformed(MalformedReason.MissingVersion) -> new JVersioned.Malformed(
        new JVersioned.MalformedReason.MissingVersion()
      ),
      VersionedTrieError.TooLarge(LimitSubject.Proof, 16777216L) -> new JVersioned.TooLarge(new JVersioned.LimitSubject.Proof(), 16777216L),
      VersionedTrieError.TooDeep(LimitSubject.Delta, 300L, 256L) -> new JVersioned.TooDeep(new JVersioned.LimitSubject.Delta(), 300L, 256L),
      VersionedTrieError.Store(StoreError.Pruned(2L, 3L))        -> new JVersioned.Store(new JStoreError.Pruned(2L, 3L)),
      VersionedTrieError.Trie(TrieError.TooLarge(5L))            -> new JVersioned.Trie(new JTrie.TooLarge(5L))
    )
    expect
      .same(VersionedTrieErrorKind.values.toVector, cases.map(_._1.kind))
      .and(expect.same(cases.map(_._2), cases.map(c => Errors.versionedTrieError(c._1))))
      .and(expect.same(JVersioned.Kind.values.toVector.filterNot(_ == JVersioned.Kind.TYPE_MISMATCH), cases.map(_._2.kind)))
  }

  pureTest("a root mismatch keeps each root optional, hex when present, and renders an absent one as none only in message()") {
    val none = java.util.Optional.empty[String]()
    def hex(h: String): java.util.Optional[String] = java.util.Optional.of(h)
    val cases: Vector[(VersionedTrieError, JVersioned.RootMismatch, String)] = Vector(
      (
        VersionedTrieError.RootMismatch(VtRootComponent.Root, Some(ByteVector(0x01)), Some(ByteVector(0x02))),
        new JVersioned.RootMismatch(RootComponent.ROOT, hex("01"), hex("02")),
        "the proof's root root is 02, not 01"
      ),
      (
        VersionedTrieError.RootMismatch(VtRootComponent.State, Some(ByteVector(0x01)), None),
        new JVersioned.RootMismatch(RootComponent.STATE, hex("01"), none),
        "the proof's state root is none, not 01"
      ),
      (
        VersionedTrieError.RootMismatch(VtRootComponent.History, None, None),
        new JVersioned.RootMismatch(RootComponent.HISTORY, none, none),
        "the proof's history root is none, not none"
      ),
      (
        VersionedTrieError.RootMismatch(VtRootComponent.Parent, None, Some(ByteVector(0xab))),
        new JVersioned.RootMismatch(RootComponent.PARENT, none, hex("ab")),
        "the proof's parent root is ab, not none"
      )
    )
    expect
      .same(cases.map(_._2: JVersioned), cases.map(c => Errors.versionedTrieError(c._1)))
      .and(expect.same(cases.map(_._3), cases.map(_._2.message)))
  }

  pureTest("every version refusal and key format maps to its exact Java mirror") {
    val formats: Vector[(VersionKeyFormat, JVersioned.VersionKeyFormat)] = Vector(
      VersionKeyFormat.Configured   -> JVersioned.VersionKeyFormat.CONFIGURED,
      VersionKeyFormat.UnsignedLong -> JVersioned.VersionKeyFormat.UNSIGNED_LONG,
      VersionKeyFormat.Bytes        -> JVersioned.VersionKeyFormat.BYTES
    )
    val refusals: Vector[(VersionRefusal, JVersioned.VersionRefusal)] =
      formats.map(f => VersionRefusal.Width(f._1, 0, 8) -> new JVersioned.VersionRefusal.Width(f._2, 0, 8)) ++ Vector(
        VersionRefusal.EncodedWidth(8, 7L)                        -> new JVersioned.VersionRefusal.EncodedWidth(8, 7L),
        VersionRefusal.ValueRange(-1L, 255L)                      -> new JVersioned.VersionRefusal.ValueRange(-1L, 255L),
        VersionRefusal.EncodedRange(ByteVector(0x01, 0x00), 255L) -> new JVersioned.VersionRefusal.EncodedRange("0100", 255L)
      )
    expect
      .same(VersionKeyFormat.values.toVector, formats.map(_._1))
      .and(expect.same(JVersioned.VersionKeyFormat.values.toVector, formats.map(_._2)))
      .and(expect.same(Vector(0, 1, 2, 3), refusals.map(_._1.ordinal).distinct.sorted))
      .and(
        expect.same(
          refusals.map(r => new JVersioned.InvalidVersion(r._2)),
          refusals.map(r => Errors.versionedTrieError(VersionedTrieError.InvalidVersion(r._1)))
        )
      )
      .and(expect.same(refusals.map(_._1.message), refusals.map(_._2.message)))
  }

  pureTest("every proof query and top slot maps to its exact Java mirror, keys previewed and versions as hex") {
    val slots: Vector[(VtTopSlot, JVersioned.TopSlot)] = Vector(
      VtTopSlot.Version     -> JVersioned.TopSlot.VERSION,
      VtTopSlot.StateRoot   -> JVersioned.TopSlot.STATE_ROOT,
      VtTopSlot.HistoryRoot -> JVersioned.TopSlot.HISTORY_ROOT
    )
    val queries: Vector[(ProofQuery, JVersioned.ProofQuery)] = Vector(
      ProofQuery.Key(Preview.of("meta"))     -> new JVersioned.ProofQuery.Key(preview("meta")),
      ProofQuery.Namespace(Preview.of("ns")) -> new JVersioned.ProofQuery.Namespace(preview("ns")),
      ProofQuery.StateRange(Preview.of("a"), Some(Preview.of("b"))) ->
      new JVersioned.ProofQuery.StateRange(preview("a"), java.util.Optional.of(preview("b"))),
      ProofQuery.StateRange(Preview.of("a"), None) -> new JVersioned.ProofQuery.StateRange(preview("a"), java.util.Optional.empty()),
      ProofQuery.Version(ByteVector(0x00, 0x01))   -> new JVersioned.ProofQuery.Version("0001"),
      ProofQuery.HistoryFromHead                   -> new JVersioned.ProofQuery.HistoryFromHead(),
      ProofQuery.Versions(ByteVector(0x01), Some(ByteVector(0x02))) ->
      new JVersioned.ProofQuery.Versions("01", java.util.Optional.of("02")),
      ProofQuery.Versions(ByteVector(0x01), None) -> new JVersioned.ProofQuery.Versions("01", java.util.Optional.empty()),
      ProofQuery.HistoryThrough(ByteVector(0x09)) -> new JVersioned.ProofQuery.HistoryThrough("09")
    ) ++ slots.map(s => ProofQuery.TopSlot(s._1) -> new JVersioned.ProofQuery.TopSlot(s._2))
    expect
      .same(VtTopSlot.values.toVector, slots.map(_._1))
      .and(expect.same(JVersioned.TopSlot.values.toVector, slots.map(_._2)))
      .and(expect.same(slots.map(_._1.wire), slots.map(_._2.wire)))
      .and(expect.same((0 until 8).toVector, queries.map(_._1.ordinal).distinct.sorted))
      .and(
        expect.same(
          queries.map(q => new JVersioned.NotCovered(q._2)),
          queries.map(q => Errors.versionedTrieError(VersionedTrieError.NotCovered(q._1)))
        )
      )
      .and(expect.same(queries.map(_._1.message), queries.map(_._2.message)))
  }

  pureTest("every limit subject and snapshot resource maps to its exact Java mirror, a snapshot total keeping what it reached") {
    val resources: Vector[(SnapshotResource, JVersioned.SnapshotResource)] = Vector(
      SnapshotResource.Items -> JVersioned.SnapshotResource.ITEMS,
      SnapshotResource.Bytes -> JVersioned.SnapshotResource.BYTES
    )
    val subjects: Vector[(LimitSubject, JVersioned.LimitSubject)] = Vector(
      LimitSubject.Proof                       -> new JVersioned.LimitSubject.Proof(),
      LimitSubject.Delta                       -> new JVersioned.LimitSubject.Delta(),
      LimitSubject.SnapshotChunk               -> new JVersioned.LimitSubject.SnapshotChunk(),
      LimitSubject.ValueCommitment             -> new JVersioned.LimitSubject.ValueCommitment(),
      LimitSubject.StateValue(Preview.of("k")) -> new JVersioned.LimitSubject.StateValue(preview("k"))
    ) ++ resources.map(r => LimitSubject.SnapshotTotal(r._1, 1025L) -> new JVersioned.LimitSubject.SnapshotTotal(r._2, 1025L))
    expect
      .same(SnapshotResource.values.toVector, resources.map(_._1))
      .and(expect.same(JVersioned.SnapshotResource.values.toVector, resources.map(_._2)))
      .and(expect.same(resources.map(_._1.message), resources.map(_._2.message)))
      .and(expect.same((0 until 6).toVector, subjects.map(_._1.ordinal).distinct.sorted))
      .and(
        expect.same(
          subjects.map(s => new JVersioned.TooLarge(s._2, 1024L)),
          subjects.map(s => Errors.versionedTrieError(VersionedTrieError.TooLarge(s._1, 1024L)))
        )
      )
      .and(
        expect.same(
          subjects.map(s => new JVersioned.TooDeep(s._2, 257L, 256L)),
          subjects.map(s => Errors.versionedTrieError(VersionedTrieError.TooDeep(s._1, 257L, 256L)))
        )
      )
      .and(expect.same(subjects.map(_._1.message), subjects.map(_._2.message)))
  }

  pureTest("every malformed reason, snapshot refusal, proof part and digest subject maps to its exact Java mirror") {
    val parts: Vector[(ProofPart, JVersioned.ProofPart)] = Vector(
      ProofPart.Top     -> JVersioned.ProofPart.TOP,
      ProofPart.State   -> JVersioned.ProofPart.STATE,
      ProofPart.History -> JVersioned.ProofPart.HISTORY
    )
    val digests: Vector[(DigestSubject, JVersioned.DigestSubject)] = Vector(
      DigestSubject.Encoded   -> JVersioned.DigestSubject.ENCODED,
      DigestSubject.Root      -> JVersioned.DigestSubject.ROOT,
      DigestSubject.StateRoot -> JVersioned.DigestSubject.STATE_ROOT
    )
    val snapshotParts: Vector[(SnapshotPart, JVersioned.SnapshotPart)] = Vector(
      SnapshotPart.State   -> JVersioned.SnapshotPart.STATE,
      SnapshotPart.History -> JVersioned.SnapshotPart.HISTORY
    )
    val snapshots: Vector[(SnapshotRefusal, JVersioned.SnapshotRefusal)] = Vector(
      SnapshotRefusal.UntrustedHead              -> new JVersioned.SnapshotRefusal.UntrustedHead(),
      SnapshotRefusal.MissingInitialHead         -> new JVersioned.SnapshotRefusal.MissingInitialHead(),
      SnapshotRefusal.RepeatedHead               -> new JVersioned.SnapshotRefusal.RepeatedHead(),
      SnapshotRefusal.AfterHeadVersion           -> new JVersioned.SnapshotRefusal.AfterHeadVersion(),
      SnapshotRefusal.StateAfterHistory          -> new JVersioned.SnapshotRefusal.StateAfterHistory(),
      SnapshotRefusal.WrongHeadStateRoot         -> new JVersioned.SnapshotRefusal.WrongHeadStateRoot(),
      SnapshotRefusal.IncompleteHistory          -> new JVersioned.SnapshotRefusal.IncompleteHistory(),
      SnapshotRefusal.NullValue(Preview.of("k")) -> new JVersioned.SnapshotRefusal.NullValue(preview("k")),
      SnapshotRefusal.KeysOutOfOrder(Preview.of("b"), Preview.of("a")) ->
      new JVersioned.SnapshotRefusal.KeysOutOfOrder(preview("b"), preview("a")),
      SnapshotRefusal
        .VersionsOutOfOrder(ByteVector(0x02), ByteVector(0x01)) -> new JVersioned.SnapshotRefusal.VersionsOutOfOrder("02", "01"),
      SnapshotRefusal.VersionAfterHead(ByteVector(0x03))        -> new JVersioned.SnapshotRefusal.VersionAfterHead("03")
    ) ++ snapshotParts.map(p => SnapshotRefusal.ChunkSize(p._1, 0, 1024) -> new JVersioned.SnapshotRefusal.ChunkSize(p._2, 0, 1024))
    val duplicate = CanonicalError.DuplicateKey(Preview.of("a"))
    val missing = DecodeFailure(Nil, DecodeReason.MissingKey(Preview.of("top")))
    val reasons: Vector[(MalformedReason, JVersioned.MalformedReason)] = Vector(
      MalformedReason.Canonical(duplicate) -> new JVersioned.MalformedReason.Canonical(new JCanonical.DuplicateKey(preview("a"))),
      MalformedReason.Decode(missing) ->
      new JVersioned.MalformedReason.Decode(new JDecodeFailure(java.util.List.of(), new JDecodeReason.MissingKey(preview("top")))),
      MalformedReason.ProofWeight(16777216L)            -> new JVersioned.MalformedReason.ProofWeight(16777216L),
      MalformedReason.WrongTopSlot(VtTopSlot.StateRoot) -> new JVersioned.MalformedReason.WrongTopSlot(JVersioned.TopSlot.STATE_ROOT),
      MalformedReason.MissingVersion                    -> new JVersioned.MalformedReason.MissingVersion(),
      MalformedReason.InvalidHeadHistory                -> new JVersioned.MalformedReason.InvalidHeadHistory(),
      MalformedReason.HistoricalProofForCurrent         -> new JVersioned.MalformedReason.HistoricalProofForCurrent(),
      MalformedReason.MissingAsOfStateRoot              -> new JVersioned.MalformedReason.MissingAsOfStateRoot(),
      MalformedReason.WriteRemoveOverlap                -> new JVersioned.MalformedReason.WriteRemoveOverlap(),
      MalformedReason.DuplicateWrite                    -> new JVersioned.MalformedReason.DuplicateWrite(),
      MalformedReason.VersionMismatch(ByteVector(0x01), ByteVector(0x02)) -> new JVersioned.MalformedReason.VersionMismatch("01", "02"),
      MalformedReason.WrongHistoricalStateRoot(ByteVector(0x03))          -> new JVersioned.MalformedReason.WrongHistoricalStateRoot("03"),
      MalformedReason.CommittedVersionClaimedAbsent(ByteVector(0x04)) -> new JVersioned.MalformedReason.CommittedVersionClaimedAbsent("04"),
      MalformedReason.AbsentVersionClaimedPresent(ByteVector(0x05))   -> new JVersioned.MalformedReason.AbsentVersionClaimedPresent("05"),
      MalformedReason.AnswerAfterTarget(ByteVector(0x07), ByteVector(0x06)) -> new JVersioned.MalformedReason.AnswerAfterTarget("07", "06"),
      MalformedReason.WrongAsOfHistory(ByteVector(0x08))                    -> new JVersioned.MalformedReason.WrongAsOfHistory("08"),
      MalformedReason.NullUpsert(Preview.of("k"))                           -> new JVersioned.MalformedReason.NullUpsert(preview("k"))
    ) ++
      digests.map(d => MalformedReason.Digest(short, d._1) -> new JVersioned.MalformedReason.Digest(jshort, d._2)) ++
      parts.map(p => MalformedReason.MissingProof(p._1) -> new JVersioned.MalformedReason.MissingProof(p._2)) ++
      snapshots.map(s => MalformedReason.Snapshot(s._1) -> new JVersioned.MalformedReason.Snapshot(s._2))
    // past Canonical, Decode and Digest (0 to 2), whose messages render their causes, the reasons read as the reference's
    val causeFree = reasons.filter(_._1.ordinal >= 3)
    expect
      .same(ProofPart.values.toVector, parts.map(_._1))
      .and(expect.same(JVersioned.ProofPart.values.toVector, parts.map(_._2)))
      .and(expect.same(parts.map(_._1.label), parts.map(_._2.label)))
      .and(expect.same(DigestSubject.values.toVector, digests.map(_._1)))
      .and(expect.same(JVersioned.DigestSubject.values.toVector, digests.map(_._2)))
      .and(expect.same(SnapshotPart.values.toVector, snapshotParts.map(_._1)))
      .and(expect.same(JVersioned.SnapshotPart.values.toVector, snapshotParts.map(_._2)))
      .and(expect.same(snapshotParts.map(_._1.label), snapshotParts.map(_._2.label)))
      .and(expect.same((0 until 12).toVector, snapshots.map(_._1.ordinal).distinct.sorted))
      .and(expect.same(snapshots.map(_._1.message), snapshots.map(_._2.message)))
      .and(expect.same((0 until 20).toVector, reasons.map(_._1.ordinal).distinct.sorted))
      .and(
        expect.same(
          reasons.map(r => new JVersioned.Malformed(r._2)),
          reasons.map(r => Errors.versionedTrieError(VersionedTrieError.Malformed(r._1)))
        )
      )
      .and(expect.same(causeFree.map(_._1.message), causeFree.map(_._2.message)))
  }
}
