package xyz.kd5ujc.accumulators

import xyz.kd5ujc.accumulators.merkle.MerkleError
import xyz.kd5ujc.accumulators.poseidon.PoseidonMerkleError
import xyz.kd5ujc.accumulators.trie.{KeyMode, TrieError}
import xyz.kd5ujc.accumulators.versioned.VersionedTrieErrorWire.given
import xyz.kd5ujc.accumulators.versioned._
import xyz.kd5ujc.core.canonical.{Preview, WireProjection}
import xyz.kd5ujc.models.{proofs_errors => wire}

import scodec.bits.ByteVector
import weaver.FunSuite

/**
 * The proof families' typed reasons project onto their generated wire views (proofs-errors.cddl), case by case: each
 * table lists every native case once, and each projected value round-trips through its generated codec.
 */
object ReasonWireSuite extends FunSuite {

  private def project[N, W](n: N)(using p: WireProjection[N, W]): W = p.wire(n)

  private def get[A](e: Either[?, A]): A = e.fold(err => throw new AssertionError(s"expected a value: $err"), identity)

  private val fixed2: KeyMode = get(KeyMode.fixed(2))
  private val variable4: KeyMode = get(KeyMode.variable(4))

  test("a Merkle proof's reasons and digest subjects project case by case") {
    val reasons: List[(MerkleError.ProofReason, wire.MerkleProofReason)] = List(
      MerkleError.ProofReason.PathTooShort(MerkleError.ProofForm.Inclusion) -> wire.MerkleProofReason.PathTooShort(
        wire.MerkleProofForm.Inclusion
      ),
      MerkleError.ProofReason.PathTooLong(MerkleError.ProofForm.Consistency) -> wire.MerkleProofReason.PathTooLong(
        wire.MerkleProofForm.Consistency
      ),
      MerkleError.ProofReason.EmptyOldTree -> wire.MerkleProofReason.EmptyOldTree,
      MerkleError.ProofReason.EqualSizes   -> wire.MerkleProofReason.EqualSizes,
      MerkleError.ProofReason.EmptyPath    -> wire.MerkleProofReason.EmptyPath
    )
    val subjects: List[(MerkleError.DigestSubject, wire.MerkleDigestSubject)] = List(
      MerkleError.DigestSubject.Path(3)       -> wire.MerkleDigestSubject.Path(3L),
      MerkleError.DigestSubject.LeafHashes(1) -> wire.MerkleDigestSubject.LeafHashes(1L),
      MerkleError.DigestSubject.LeafHash      -> wire.MerkleDigestSubject.LeafHash,
      MerkleError.DigestSubject.Root          -> wire.MerkleDigestSubject.Root,
      MerkleError.DigestSubject.OldRoot       -> wire.MerkleDigestSubject.OldRoot,
      MerkleError.DigestSubject.NewRoot       -> wire.MerkleDigestSubject.NewRoot
    )
    expect
      .same(reasons.map(_._2), reasons.map(r => project[MerkleError.ProofReason, wire.MerkleProofReason](r._1)))
      .and(
        expect.same(
          reasons.map(r => Right(r._2)),
          reasons.map(r => wire.MerkleProofReason.codec.encode(r._2).flatMap(wire.MerkleProofReason.codec.decoder.decode))
        )
      )
      .and(expect.same(subjects.map(_._2), subjects.map(s => project[MerkleError.DigestSubject, wire.MerkleDigestSubject](s._1))))
  }

  test("a trie's key, node, proof and digest reasons and queries project case by case") {
    val keys: List[(TrieError.KeyReason, wire.TrieKeyReason)] = List(
      TrieError.KeyReason.FixedLength(2, 3L)       -> wire.TrieKeyReason.FixedLength(2L, 3L),
      TrieError.KeyReason.VariableLength(4, 5L)    -> wire.TrieKeyReason.VariableLength(4L, 5L),
      TrieError.KeyReason.FixedWidth(0, 1024)      -> wire.TrieKeyReason.FixedWidth(1024L),
      TrieError.KeyReason.VariableWidth(-1, 65535) -> wire.TrieKeyReason.VariableWidth(65535L),
      TrieError.KeyReason.StoreMode(fixed2, variable4) -> wire.TrieKeyReason
        .StoreMode(wire.TrieKeyMode.Fixed(2L), wire.TrieKeyMode.Variable(4L))
    )
    val proofs: List[(TrieError.ProofReason, wire.TrieProofReason)] = List(
      TrieError.ProofReason.LeafEnd(17L, fixed2)       -> wire.TrieProofReason.LeafEnd(BigInt(17), wire.TrieKeyMode.Fixed(2L)),
      TrieError.ProofReason.BranchChildren             -> wire.TrieProofReason.BranchChildren,
      TrieError.ProofReason.BranchValue(4L, variable4) -> wire.TrieProofReason.BranchValue(BigInt(4), wire.TrieKeyMode.Variable(4L)),
      TrieError.ProofReason.BranchDepth(16L, fixed2)   -> wire.TrieProofReason.BranchDepth(BigInt(16), wire.TrieKeyMode.Fixed(2L)),
      TrieError.ProofReason.IncompleteListing          -> wire.TrieProofReason.IncompleteListing
    )
    val subjects: List[(TrieError.DigestSubject, wire.TrieDigestSubject)] = List(
      TrieError.DigestSubject.Root                                      -> wire.TrieDigestSubject.Root,
      TrieError.DigestSubject.Record(2, TrieError.RecordField.StubHash) -> wire.TrieDigestSubject.Record(2L, wire.TrieRecordField.StubHash),
      TrieError.DigestSubject.Record(3, TrieError.RecordField.LeafValue) -> wire.TrieDigestSubject
        .Record(3L, wire.TrieRecordField.LeafValue),
      TrieError.DigestSubject.Record(4, TrieError.RecordField.BranchValue) -> wire.TrieDigestSubject.Record(
        4L,
        wire.TrieRecordField.BranchValue
      ),
      TrieError.DigestSubject.ValueHash(5) -> wire.TrieDigestSubject.ValueHash(5L)
    )
    val queries: List[(TrieError.Query, wire.TrieQuery)] =
      List(
        TrieError.Query.Key    -> wire.TrieQuery.Key,
        TrieError.Query.Prefix -> wire.TrieQuery.Prefix,
        TrieError.Query.Range  -> wire.TrieQuery.Range
      )
    expect
      .same(keys.map(_._2), keys.map(k => project[TrieError.KeyReason, wire.TrieKeyReason](k._1)))
      .and(expect.same(proofs.map(_._2), proofs.map(p => project[TrieError.ProofReason, wire.TrieProofReason](p._1))))
      .and(
        expect.same(
          proofs.map(p => Right(p._2)),
          proofs.map(p => wire.TrieProofReason.codec.encode(p._2).flatMap(wire.TrieProofReason.codec.decoder.decode))
        )
      )
      .and(expect.same(subjects.map(_._2), subjects.map(s => project[TrieError.DigestSubject, wire.TrieDigestSubject](s._1))))
      .and(expect.same(TrieError.Query.values.length, queries.size))
      .and(expect.same(queries.map(_._2), queries.map(q => project[TrieError.Query, wire.TrieQuery](q._1))))
      .and(
        expect.same(
          List(wire.TrieNodeReason.BranchChildren),
          TrieError.NodeReason.values.toList.map(r => project[TrieError.NodeReason, wire.TrieNodeReason](r))
        )
      )
  }

  test("a Poseidon tree's element subjects project case by case") {
    val subjects: List[(PoseidonMerkleError.ElementSubject, wire.PoseidonElementSubject)] = List(
      PoseidonMerkleError.ElementSubject.Sibling(2) -> wire.PoseidonElementSubject.Sibling(2L),
      PoseidonMerkleError.ElementSubject.Leaf       -> wire.PoseidonElementSubject.Leaf,
      PoseidonMerkleError.ElementSubject.Root       -> wire.PoseidonElementSubject.Root,
      PoseidonMerkleError.ElementSubject.Entry(7)   -> wire.PoseidonElementSubject.Entry(7L)
    )
    expect.same(subjects.map(_._2), subjects.map(s => project[PoseidonMerkleError.ElementSubject, wire.PoseidonElementSubject](s._1)))
  }

  test("a version refusal names a version by its sign and bit length, and a width by its bound") {
    val refusals: List[(VersionRefusal, wire.VersionRefusal)] = List(
      VersionRefusal.Width(VersionKeyFormat.Configured, 0, 1024) -> wire.VersionRefusal.Width(wire.VersionKeyFormat.Configured, 1024L),
      VersionRefusal.Width(VersionKeyFormat.UnsignedLong, 9, 8)  -> wire.VersionRefusal.Width(wire.VersionKeyFormat.UnsignedLong, 8L),
      VersionRefusal.Width(VersionKeyFormat.Bytes, 2000, 1024)   -> wire.VersionRefusal.Width(wire.VersionKeyFormat.Bytes, 1024L),
      VersionRefusal.EncodedWidth(8, 7L)                         -> wire.VersionRefusal.EncodedWidth(8L, 7L),
      VersionRefusal.ValueRange(-1L, Long.MaxValue)              -> wire.VersionRefusal.ValueRange(true, 1L, BigInt(Long.MaxValue)),
      VersionRefusal.ValueRange(Long.MinValue, Long.MaxValue)    -> wire.VersionRefusal.ValueRange(true, 64L, BigInt(Long.MaxValue)),
      VersionRefusal.ValueRange(300L, 255L)                      -> wire.VersionRefusal.ValueRange(false, 9L, BigInt(255)),
      VersionRefusal.EncodedRange(ByteVector.fromLong(Long.MinValue), Long.MaxValue) -> wire.VersionRefusal
        .EncodedRange(64L, BigInt(Long.MaxValue))
    )
    expect
      .same(refusals.map(_._2), refusals.map(r => project[VersionRefusal, wire.VersionRefusal](r._1)))
      .and(
        expect.same(
          refusals.map(r => Right(r._2)),
          refusals.map(r => wire.VersionRefusal.codec.encode(r._2).flatMap(wire.VersionRefusal.codec.decoder.decode))
        )
      )
  }

  test("a versioned trie's queries, limits and snapshot refusals project case by case, keys as their full hex") {
    val a = Preview.of("a/1")
    val b = Preview.of("a/2")
    val k1 = ByteVector(0, 1)
    val k2 = ByteVector(0, 2)
    val queries: List[(ProofQuery, wire.VtProofQuery)] = List(
      ProofQuery.Key(a)                       -> wire.VtProofQuery.Key(a),
      ProofQuery.Namespace(a)                 -> wire.VtProofQuery.Namespace(a),
      ProofQuery.StateRange(a, Some(b))       -> wire.VtProofQuery.StateRange(a, Some(b)),
      ProofQuery.TopSlot(VtTopSlot.StateRoot) -> wire.VtProofQuery.TopSlot(wire.VtTopSlot.StateRoot),
      ProofQuery.Version(k1)                  -> wire.VtProofQuery.Version("0001"),
      ProofQuery.HistoryFromHead              -> wire.VtProofQuery.HistoryFromHead,
      ProofQuery.Versions(k1, None)           -> wire.VtProofQuery.Versions("0001", None),
      ProofQuery.HistoryThrough(k2)           -> wire.VtProofQuery.HistoryThrough("0002")
    )
    val limits: List[(LimitSubject, wire.VtLimitSubject)] = List(
      LimitSubject.Proof                                     -> wire.VtLimitSubject.Proof,
      LimitSubject.Delta                                     -> wire.VtLimitSubject.Delta,
      LimitSubject.SnapshotChunk                             -> wire.VtLimitSubject.SnapshotChunk,
      LimitSubject.ValueCommitment                           -> wire.VtLimitSubject.ValueCommitment,
      LimitSubject.StateValue(a)                             -> wire.VtLimitSubject.StateValue(a),
      LimitSubject.SnapshotTotal(SnapshotResource.Bytes, 9L) -> wire.VtLimitSubject.SnapshotTotal(wire.VtSnapshotResource.Bytes)
    )
    val snapshots: List[(SnapshotRefusal, wire.VtSnapshotRefusal)] = List(
      SnapshotRefusal.UntrustedHead                            -> wire.VtSnapshotRefusal.UntrustedHead,
      SnapshotRefusal.MissingInitialHead                       -> wire.VtSnapshotRefusal.MissingInitialHead,
      SnapshotRefusal.RepeatedHead                             -> wire.VtSnapshotRefusal.RepeatedHead,
      SnapshotRefusal.AfterHeadVersion                         -> wire.VtSnapshotRefusal.AfterHeadVersion,
      SnapshotRefusal.StateAfterHistory                        -> wire.VtSnapshotRefusal.StateAfterHistory,
      SnapshotRefusal.WrongHeadStateRoot                       -> wire.VtSnapshotRefusal.WrongHeadStateRoot,
      SnapshotRefusal.IncompleteHistory                        -> wire.VtSnapshotRefusal.IncompleteHistory,
      SnapshotRefusal.ChunkSize(SnapshotPart.History, 0, 4096) -> wire.VtSnapshotRefusal.ChunkSize(wire.VtSnapshotPart.History, 0L, 4096L),
      SnapshotRefusal.NullValue(a)                             -> wire.VtSnapshotRefusal.NullValue(a),
      SnapshotRefusal.KeysOutOfOrder(b, a)                     -> wire.VtSnapshotRefusal.KeysOutOfOrder(b, a),
      SnapshotRefusal.VersionsOutOfOrder(k2, k1)               -> wire.VtSnapshotRefusal.VersionsOutOfOrder("0002", "0001"),
      SnapshotRefusal.VersionAfterHead(k2)                     -> wire.VtSnapshotRefusal.VersionAfterHead("0002")
    )
    val parts: List[(ProofPart, wire.VtProofPart)] =
      List(ProofPart.Top -> wire.VtProofPart.Top, ProofPart.State -> wire.VtProofPart.State, ProofPart.History -> wire.VtProofPart.History)
    val digests: List[(DigestSubject, wire.VtDigestSubject)] = List(
      DigestSubject.Encoded   -> wire.VtDigestSubject.Encoded,
      DigestSubject.Root      -> wire.VtDigestSubject.Root,
      DigestSubject.StateRoot -> wire.VtDigestSubject.StateRoot
    )
    expect
      .same(queries.map(_._2), queries.map(q => project[ProofQuery, wire.VtProofQuery](q._1)))
      .and(expect.same(limits.map(_._2), limits.map(l => project[LimitSubject, wire.VtLimitSubject](l._1))))
      .and(expect.same(snapshots.map(_._2), snapshots.map(s => project[SnapshotRefusal, wire.VtSnapshotRefusal](s._1))))
      .and(
        expect.same(
          snapshots.map(s => Right(s._2)),
          snapshots.map(s => wire.VtSnapshotRefusal.codec.encode(s._2).flatMap(wire.VtSnapshotRefusal.codec.decoder.decode))
        )
      )
      .and(expect.same(ProofPart.values.length, parts.size))
      .and(expect.same(parts.map(_._2), parts.map(p => project[ProofPart, wire.VtProofPart](p._1))))
      .and(expect.same(DigestSubject.values.length, digests.size))
      .and(expect.same(digests.map(_._2), digests.map(d => project[DigestSubject, wire.VtDigestSubject](d._1))))
  }

  test("a version key's hex is bounded on the wire: a decoded one past 2048 characters is refused by its length") {
    val long = "00" * 1025
    expect
      .same(Right("00" * 1024), wire.VersionKeyHex.codec.encode("00" * 1024).flatMap(wire.VersionKeyHex.codec.decoder.decode))
      .and(expect(wire.VersionKeyHex.codec.encode(long).isLeft, "an over-long key hex does not encode"))
  }
}
