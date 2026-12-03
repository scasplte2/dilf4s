package xyz.kd5ujc.accumulators.versioned

import cats.Functor
import cats.effect.Concurrent
import cats.mtl.{Handle, Raise}
import cats.syntax.all._

import xyz.kd5ujc.accumulators.trie.{TrieError, TrieHashing, TrieProof, TrieStore}
import xyz.kd5ujc.accumulators.versioned.VersionedTrie.Head
import xyz.kd5ujc.core.canonical.CanonicalValue.CNull
import xyz.kd5ujc.core.canonical.{CanonicalValue, Cbor}
import xyz.kd5ujc.core.hash.Digest
import xyz.kd5ujc.storage._

import fs2.Stream
import scodec.bits.ByteVector

/**
 * A commit computed but not written (docs/specs/versioned-trie.md §4): the head and root it would produce, and the staged
 * writes of every store. A draft can be extended by further drafts; committing one writes its whole chain, or nothing
 * if the store was mutated since the revision it was staged against (even if the store has since returned to the
 * same version).
 */
final case class Draft[V, H] private[versioned] (
  head:                            Head[V, H],
  root:                            Digest[H],
  private[versioned] val base:     Option[ByteVector],
  private[versioned] val revision: Revision,
  private[versioned] val state:    TrieStore.Staged[H],
  private[versioned] val history:  TrieStore.Staged[H],
  private[versioned] val values:   VersionedStore.Staged,
  private[versioned] val index:    RawBatch
)

/**
 * A versioned trie (docs/specs/versioned-trie.md): an application commits a batch of writes at a strictly
 * increasing version `V`, and every commit yields one commitment root over the version, the state and the history of
 * all committed versions. Every mutation is one atomic compare-and-write over all of the layer's stores.
 */
trait VersionedTrieStore[F[_], V, H] {

  /** The latest commit, or `None` before the first. */
  def head: F[Option[Head[V, H]]]

  /** The head as it was at a committed version; `None` if `v` was never committed, `NotRetained` if pruned. */
  def headAt(v: V): F[Option[Head[V, H]]]

  /** The commit `commit(expected, next, batch)` would make, with no write. */
  def preview(next: V, batch: Batch[StateKey, CanonicalValue]): F[Draft[V, H]]

  /** A further commit on top of an unwritten draft. */
  def previewOn(draft: Draft[V, H], next: V, batch: Batch[StateKey, CanonicalValue]): F[Draft[V, H]]

  /**
   * Commits `batch` at `next`, which must exceed the head's version; `expected` must be the head's version (`None`
   * before the first commit). Committing the head version again, against its parent, is idempotent if the batch gives
   * the same state, and a `CommitRewrite` otherwise. A null value deletes its key.
   */
  def commit(expected: Option[V], next: V, batch: Batch[StateKey, CanonicalValue]): F[Head[V, H]]

  /** Writes a draft's whole chain in one compare-and-write; a `VersionConflict` if the store moved since. */
  def commitDraft(draft: Draft[V, H]): F[Head[V, H]]

  /** The current value, or the value at a committed, retained version. */
  def get(key: StateKey, at: Option[V] = None): F[Option[CanonicalValue]]

  /** The current entries, of one namespace or all, in key order. */
  def scan(ns: Option[StateNamespace] = None): Stream[F, (StateKey, CanonicalValue)]

  /** The head, with the history trie's tail from the head version up (the head invariant, §3). */
  def proveHead: F[VersionedTrieProof[V, H]]

  /** Keys, namespaces and ranges of the current state, or of a retained past version's state. */
  def proveState(q: StateQuery, at: Option[V] = None): F[VersionedTrieProof[V, H]]

  /** Whether `u` was committed, and its state root if so. */
  def proveVersion(u: V): F[VersionedTrieProof[V, H]]

  /** The latest version at or before `t`, or that there is none. */
  def proveAsOf(t: V): F[VersionedTrieProof[V, H]]

  /** Every committed version in `[from, until)` with its state root, complete: an epoch is such a range. */
  def proveVersions(from: V, until: Option[V]): F[VersionedTrieProof[V, H]]

  /** The change a retained version made, between its parent's head and its own. */
  def delta(v: V): F[Delta[V, H]]

  /**
   * The head, the current entries and the committed versions, in chunks of at most `chunkEntries` items and
   * `VersionedTrie.MaxChunkBytes` bytes, for bootstrapping a replica or a store (§7).
   */
  def snapshot(chunkEntries: Int = VersionedTrie.MaxChunkEntries): Stream[F, SnapshotChunk[V, H]]

  /**
   * Loads a snapshot, checked against a head the caller already trusts, into an empty store, in one write. The store
   * is then exactly as if it had committed every version of the snapshot's history and pruned through the head
   * version (§4): every version stays attestable, states before the head are not retained, and commits continue from
   * the head. A store that is not empty is a `VersionConflict` against no head.
   */
  def restore(trusted: Head[V, H], budget: SnapshotBudget, snapshot: Snapshot[V, H]): F[Head[V, H]]

  /**
   * [[restore]] from a chunk stream, refused at the first chunk that the incremental reader rejects, within `budget`,
   * pulling no chunk after it; nothing is staged before both roots are rebuilt.
   */
  def restoreFrom(trusted: Head[V, H], budget: SnapshotBudget, chunks: Stream[F, SnapshotChunk[V, H]]): F[Head[V, H]]

  /** Discards every version after `to`. */
  def rollback(to: V): F[Unit]

  /**
   * Discards states and values below `through`: past states before it can no longer be read or proven, and its delta
   * is gone. The history trie stays whole at the head, so every version stays attestable.
   */
  def prune(through: V): F[Unit]
}

object VersionedTrieStore {

  /**
   * The store over `raw`, under `<name>/state`, `<name>/hist`, `<name>/vals` and `<name>/vidx`. Opening checks that the
   * stores are at the same internal sequence, which every write keeps (they only ever move together).
   */
  def make[F[_]: Concurrent, V, H](raw: RawStore[F], name: String)(
    implicit V: VersionKey[V],
    T:          TrieHashing[H],
    R:          Handle[F, VersionedTrieError]
  ): F[VersionedTrieStore[F, V, H]] = {
    implicit val rs: Raise[F, StoreError] = via[F, StoreError](VersionedTrieError.Store(_))
    implicit val rt: Raise[F, TrieError] = via[F, TrieError](fromTrie)
    def lift[A](e: Either[VersionedTrieError, A]): F[A] = e.fold(R.raise[VersionedTrieError, A], _.pure[F])
    for {
      modes   <- lift((VersionedTrie.stateMode, VersionedTrie.historyMode[V]).tupled)
      indexes <- lift((Namespace(s"$name/vidx/v"), Namespace(s"$name/vidx/s")).tupled.leftMap(VersionedTrieError.Store(_)))
      state   <- TrieStore.make[F, H](raw, s"$name/state", modes._1)
      history <- TrieStore.make[F, H](raw, s"$name/hist", modes._2)
      values  <- VersionedStore.make[F, StateKey, CanonicalValue](raw, s"$name/vals")
      store = new Impl[F, V, H](raw, state, history, values, indexes._1.prefix, indexes._2.prefix)
      _ <- store.checkAligned
    } yield store
  }

  /** Raises an inner store's error as the versioned trie's, so callers handle one error type. */
  private def via[F[_], E](wrap: E => VersionedTrieError)(implicit R: Raise[F, VersionedTrieError]): Raise[F, E] =
    new Raise[F, E] {
      def functor: Functor[F] = R.functor
      def raise[E2 <: E, A](e: E2): F[A] = R.raise[VersionedTrieError, A](wrap(e))
    }

  /** The head at an internal sequence number: every store is at this sequence. */
  final private case class Current[V, H](seq: Long, head: Head[V, H])

  final private class Impl[F[_]: Concurrent, V, H](
    raw:       RawStore[F],
    state:     TrieStore[F, H],
    history:   TrieStore[F, H],
    values:    VersionedStore[F, StateKey, CanonicalValue],
    byVersion: ByteVector,
    bySeq:     ByteVector
  )(implicit V: VersionKey[V], T: TrieHashing[H], R: Handle[F, VersionedTrieError])
      extends VersionedTrieStore[F, V, H] {

    private def fail[A](e:         VersionedTrieError): F[A] = R.raise[VersionedTrieError, A](e)
    private def lift[A](e:         Either[VersionedTrieError, A]): F[A] = e.fold(fail[A], _.pure[F])
    private def corrupt[A](reason: CorruptionReason): F[A] = fail(VersionedTrieError.Store(StoreError.Corrupt(reason)))
    private def vkey(v:            V): F[ByteVector] = lift(V.keyOf(v))
    private def version(n:         Long): Version = Version.unsafe(n)
    private def after(a:           ByteVector, b: ByteVector): Boolean = Cbor.compareBytes(a, b) > 0

    // ---- the version index: vkey(V) -> seq, and seq -> vkey(V) ‖ stateRoot (kept whole: pruning never touches it)

    private def seqKey(n: Long): ByteVector = bySeq ++ ByteVector.fromLong(n)

    private def indexWrites(n: Long, vk: ByteVector, stateRoot: Digest[H]): RawBatch =
      RawBatch.put(byVersion ++ vk, ByteVector.fromLong(n)) ++ RawBatch.put(seqKey(n), vk ++ stateRoot.bytes)

    private def seqOf(vk: ByteVector): F[Option[Long]] =
      raw
        .get(byVersion ++ vk)
        .flatMap(
          _.traverse(b =>
            if (b.size == 8L) b.toLong(signed = false).pure[F]
            else corrupt[Long](CorruptionReason.Width(StoredRecord.VersionIndex, b.size, 8))
          )
        )

    private def decodeEntry(b: ByteVector): F[(ByteVector, Digest[H])] =
      if (b.size <= V.width.toLong) corrupt(CorruptionReason.SequenceRecordTooShort(b.size, V.width.toLong + 1))
      else
        Digest
          .fromBytes[H](b.drop(V.width.toLong))(using T.hasher)
          .fold(e => corrupt(CorruptionReason.Hash(e)), d => (b.take(V.width.toLong), d).pure[F])

    private def entryAt(n: Long): F[Option[(ByteVector, Digest[H])]] = raw.get(seqKey(n)).flatMap(_.traverse(decodeEntry))

    private def requireEntry(n: Long): F[(ByteVector, Digest[H])] =
      entryAt(n).flatMap(_.fold(corrupt[(ByteVector, Digest[H])](CorruptionReason.MissingSequenceEntry(n)))(_.pure[F]))

    private def requireSeq(vk: ByteVector): F[Long] =
      seqOf(vk).flatMap(_.fold(fail[Long](VersionedTrieError.UnknownVersion(versionHex(vk))))(_.pure[F]))

    /** The sequence of a committed version whose state is retained. */
    private def retainedSeq(vk: ByteVector): F[Long] =
      (requireSeq(vk), state.floor).tupled.flatMap {
        case (n, f) => if (n < f.value) fail(VersionedTrieError.NotRetained(versionHex(vk))) else n.pure[F]
      }

    private def headOfSeq(n: Long): F[Option[Head[V, H]]] =
      if (n == 0L) Option.empty[Head[V, H]].pure[F]
      else
        (requireEntry(n), history.root(version(n))).tupled.flatMap {
          case ((vk, stateRoot), historyRoot) => lift(V.decode(vk)).map(v => Option(Head(v, stateRoot, historyRoot)))
        }

    private def current: F[Current[V, H]] =
      state.latest.flatMap(n =>
        headOfSeq(n.value).flatMap(_.fold(fail[Current[V, H]](VersionedTrieError.Empty))(h => Current(n.value, h).pure[F]))
      )

    private def unguardedHead: F[Option[Head[V, H]]] = state.latest.flatMap(n => headOfSeq(n.value))

    private def headKey: F[Option[ByteVector]] = unguardedHead.flatMap(_.traverse(h => vkey(h.version)))

    // ---- revisions (§10): a mutation reads them before anything else and guards its one write on them; a read-only
    // operation of several reads compares them before and after. Generations never repeat, so equal means unmutated.

    private def revision: F[Revision] = (state.revision, history.revision, values.revision).mapN(_ ++ _ ++ _)

    /** The head's key for a conflict report; a read that a concurrent mutation breaks reports no head. */
    private def reportedHead: F[Option[ByteVector]] = R.attempt(headKey).map(_.toOption.flatten)

    private def moved[A](was: Option[ByteVector]): F[A] =
      reportedHead.flatMap(now => fail[A](VersionedTrieError.VersionConflict(was.map(versionHex), now.map(versionHex))))

    /**
     * Runs `fa`, whose reads all follow `rev`. A failure while the store moved past `rev` is a version conflict: a read
     * that found a record gone, or half of a later state, was racing a mutation, not seeing corruption.
     */
    private def within[A](rev: Revision, was: Option[ByteVector])(fa: F[A]): F[A] =
      R.attempt(fa).flatMap(_.fold(e => revision.flatMap(now => if (now == rev) fail[A](e) else moved[A](was)), _.pure[F]))

    /** A mutation: the revision first, then everything it decides on, all within that revision. */
    private def mutation[A](body: Revision => F[A]): F[A] =
      for {
        rev <- revision
        was <- reportedHead
        a   <- within(rev, was)(body(rev))
      } yield a

    /** Refuses a write if the store was mutated after `r` was read. */
    private def guardedWrite(r: Revision, batch: RawBatch, was: Option[ByteVector]): F[Unit] =
      raw.writeIf(r.guards, batch).flatMap(wrote => if (wrote) ().pure[F] else moved[Unit](was))

    /** Fails if the store was mutated after `r` was read. */
    private def unchangedSince(r: Revision, was: Option[ByteVector]): F[Unit] =
      revision.flatMap(now => if (now == r) ().pure[F] else moved[Unit](was))

    /** A read-only operation of several reads, refused if the store was mutated while it read. */
    private def stable[A](fa: F[A]): F[A] =
      for {
        r   <- revision
        was <- reportedHead
        a   <- within(r, was)(fa)
        _   <- unchangedSince(r, was)
      } yield a

    /** The stores' step, judged only once the reads are known to be of one revision: a racing writer is not corruption. */
    def checkAligned: F[Unit] =
      stable((state.latest, history.latest, values.latest).tupled.flatMap {
        case (s, h, v) =>
          if (s != h || s != v) Option(CorruptionReason.StoresOutOfStep(s.value, h.value, v.value): CorruptionReason).pure[F]
          else
            (entryAt(s.value), entryAt(s.value + 1)).tupled.map {
              case (here, next) =>
                Option.when((s.value > 0L && here.isEmpty) || next.isDefined)(
                  CorruptionReason.IndexOutOfStep(s.value, here.isDefined, next.isDefined): CorruptionReason
                )
            }
      }).flatMap(_.traverse_(corrupt[Unit]))

    // ---- reads

    def head: F[Option[Head[V, H]]] = stable(unguardedHead)

    def headAt(v: V): F[Option[Head[V, H]]] =
      stable(
        vkey(v).flatMap(vk =>
          seqOf(vk).flatMap(_.flatTraverse { n =>
            history.floor.flatMap(f =>
              if (n < f.value) fail[Option[Head[V, H]]](VersionedTrieError.NotRetained(versionHex(vk))) else headOfSeq(n)
            )
          })
        )
      )

    def get(key: StateKey, at: Option[V]): F[Option[CanonicalValue]] =
      at.fold(values.get(key))(u => stable(vkey(u).flatMap(retainedSeq).flatMap(n => values.getAt(key, version(n)))))

    def scan(ns: Option[StateNamespace]): Stream[F, (StateKey, CanonicalValue)] =
      values.scan(ns.fold[KeyRange[StateKey]](KeyRange.All)(n => KeyRange.EncodedPrefix(n.prefix)))

    // ---- commits

    /** A batch's final write per key; a null value is a delete, as a null map value is absent (canonical-encoding.md §1). */
    private def finals(batch: Batch[StateKey, CanonicalValue]): Vector[(StateKey, Option[CanonicalValue])] =
      batch.last.map { case (k, v) => k -> v.filter(_ != CNull) }

    private def valueBatch(fs: Vector[(StateKey, Option[CanonicalValue])]): Batch[StateKey, CanonicalValue] =
      Batch(fs.map { case (k, v) => v.fold[Op[StateKey, CanonicalValue]](Op.Delete(k))(Op.Put(k, _)) })

    private def trieOps(fs: Vector[(StateKey, Option[CanonicalValue])]): F[List[(ByteVector, Option[Digest[H]])]] =
      lift(fs.toList.traverse { case (k, v) => v.traverse(VersionedTrie.valueHash[H]).map(k.bytes -> _) })

    /**
     * The delta a version will serve must decode in every replica: one heavier than `ProofInput.MaxProofWeight` is
     * refused first, from the values' cached weights, before any value is measured, hashed or encoded and before
     * anything is written (`TooLarge` with that limit). A head's record has a fixed shape (the version key's width and
     * two digests), so a head of the next version over empty roots stands in for the head and for the parent (when
     * there is one: the draft it is staged on, or the head on disk), and the weight is the delta's own. Deletes of
     * absent keys are counted too, so the check errs only towards refusing.
     */
    private def deliverable(hasParent: Boolean, next: V, fs: Vector[(StateKey, Option[CanonicalValue])]): F[Unit] = {
      val shape = Head(next, T.empty, T.empty)
      lift(
        VersionedTrieWire.encodeDelta(
          Delta(
            Option.when(hasParent)(shape),
            shape,
            fs.toList.collect { case (k, Some(x)) => k -> x },
            fs.toList.collect { case (k, None) => k }
          )
        )
      ).void
    }

    private def draft(
      base:    Option[ByteVector],
      rev:     Revision,
      next:    V,
      nk:      ByteVector,
      seq:     Long,
      s:       TrieStore.Staged[H],
      h:       F[TrieStore.Staged[H]],
      v:       F[VersionedStore.Staged],
      indexed: RawBatch
    ): F[Draft[V, H]] =
      (h, v).tupled.flatMap {
        case (hs, vs) =>
          val head = Head(next, s.root, hs.root)
          lift(VersionedTrie.root(head)).map(root => Draft(head, root, base, rev, s, hs, vs, indexed ++ indexWrites(seq, nk, s.root)))
      }

    private def checkValues(fs: Vector[(StateKey, Option[CanonicalValue])]): F[Unit] =
      lift(fs.traverse_ { case (k, v) => v.traverse_(VersionedTrie.checkValue(k, _)) })

    /**
     * A batch's checks in their order, each only once the last has passed: what each value's cached depth and weight
     * refuse (O(1) each), then the delta's weight (cached, O(entries)), then each value's measured length (O(min(weight,
     * 1 MiB)) each).
     */
    private def checkBatch(hasParent: Boolean, next: V, fs: Vector[(StateKey, Option[CanonicalValue])]): F[Unit] =
      lift(fs.traverse_ {
        case (k, Some(v)) if v.depth > VersionedTrie.MaxValueDepth || v.weight > VersionedTrie.MaxValueBytes =>
          VersionedTrie.checkValue(k, v)
        case _ => ().asRight[VersionedTrieError]
      }) >> deliverable(hasParent, next, fs) >> checkValues(fs)

    private def stageOnDisk(
      rev:   Revision,
      n:     Long,
      base:  Option[ByteVector],
      next:  V,
      nk:    ByteVector,
      batch: Batch[StateKey, CanonicalValue]
    ): F[Draft[V, H]] = {
      val fs = finals(batch)
      checkBatch(base.isDefined, next, fs) >> trieOps(fs).flatMap(state.stage(version(n), _)).flatMap { s =>
        draft(
          base,
          rev,
          next,
          nk,
          n + 1,
          s,
          history.stage(version(n), List(nk -> Some(VersionedTrie.bytesHash[H](s.root.bytes)))),
          values.stage(version(n), valueBatch(fs)),
          RawBatch.empty
        )
      }
    }

    def preview(next: V, batch: Batch[StateKey, CanonicalValue]): F[Draft[V, H]] =
      mutation { rev =>
        for {
          nk  <- vkey(next)
          n   <- state.latest
          cur <- headKey
          _ <- cur
            .filterNot(after(nk, _))
            .traverse_(k => fail[Unit](VersionedTrieError.VersionNotIncreasing(versionHex(k), versionHex(nk))))
          d <- stageOnDisk(rev, n.value, cur, next, nk, batch)
        } yield d
      }

    def previewOn(d: Draft[V, H], next: V, batch: Batch[StateKey, CanonicalValue]): F[Draft[V, H]] =
      within(d.revision, d.base)(
        for {
          nk <- vkey(next)
          dk <- vkey(d.head.version)
          _  <- if (after(nk, dk)) ().pure[F] else fail[Unit](VersionedTrieError.VersionNotIncreasing(versionHex(dk), versionHex(nk)))
          fs = finals(batch)
          // staged on a draft: it is the parent
          _   <- checkBatch(hasParent = true, next, fs)
          ops <- trieOps(fs)
          s   <- state.stageOn(d.state, ops)
          nd <- draft(
            d.base,
            d.revision,
            next,
            nk,
            s.version.value,
            s,
            history.stageOn(d.history, List(nk -> Some(VersionedTrie.bytesHash[H](s.root.bytes)))),
            values.stageOn(d.values, valueBatch(fs)),
            d.index
          )
        } yield nd
      )

    /** Guarded on the revision the chain was staged against: every stage read after it, so equal means none is stale. */
    def commitDraft(d: Draft[V, H]): F[Head[V, H]] =
      guardedWrite(d.revision, d.state.batch ++ d.history.batch ++ d.values.batch ++ d.index, d.base).as(d.head)

    def commit(expected: Option[V], next: V, batch: Batch[StateKey, CanonicalValue]): F[Head[V, H]] =
      mutation { rev =>
        for {
          nk  <- vkey(next)
          ek  <- expected.traverse(vkey)
          n   <- state.latest
          cur <- unguardedHead
          ck  <- cur.traverse(h => vkey(h.version))
          result <- (cur, ck) match {
            case (Some(h), Some(k)) if k == nk && !ek.contains(k) => recommit(rev, n.value, h, nk, ek, batch)
            case _ if ek != ck =>
              unchangedSince(rev, ck) >> fail[Head[V, H]](VersionedTrieError.VersionConflict(ek.map(versionHex), ck.map(versionHex)))
            case (_, Some(k)) if !after(nk, k) =>
              unchangedSince(rev, ck) >> fail[Head[V, H]](VersionedTrieError.VersionNotIncreasing(versionHex(k), versionHex(nk)))
            case _ => stageOnDisk(rev, n.value, ck, next, nk, batch).flatMap(commitDraft)
          }
        } yield result
      }

    /** The head committed again against its parent: the same state is the same commit; any other is a rewrite. */
    private def recommit(
      rev:   Revision,
      n:     Long,
      h:     Head[V, H],
      nk:    ByteVector,
      ek:    Option[ByteVector],
      batch: Batch[StateKey, CanonicalValue]
    ): F[Head[V, H]] =
      for {
        parent <- if (n <= 1L) Option.empty[ByteVector].pure[F] else requireEntry(n - 1).map(e => Option(e._1))
        _      <- if (ek == parent) ().pure[F] else fail[Unit](VersionedTrieError.VersionConflict(ek.map(versionHex), Some(versionHex(nk))))
        floor  <- state.floor
        _      <- if (n - 1 < floor.value) fail[Unit](VersionedTrieError.NotRetained(versionHex(nk))) else ().pure[F]
        ops    <- trieOps(finals(batch))
        root   <- state.rootAfter(version(n - 1), ops)
        // every answer above is of one revision only if the store did not move while they were read
        _ <- unchangedSince(rev, Some(nk))
        _ <- if (root == h.stateRoot) ().pure[F] else fail[Unit](VersionedTrieError.CommitRewrite(versionHex(nk)))
      } yield h

    // ---- proofs

    private def topProof(h: Head[V, H]): F[TrieProof[H]] = lift(VersionedTrie.topProof(h))

    def proveHead: F[VersionedTrieProof[V, H]] =
      stable(
        for {
          cur  <- current
          hk   <- vkey(cur.head.version)
          top  <- topProof(cur.head)
          hist <- history.prove(Nil, Nil, version(cur.seq), List(hk -> None))
        } yield VersionedTrieProof(cur.head, top, None, Some(hist), None)
      )

    def proveState(q: StateQuery, at: Option[V]): F[VersionedTrieProof[V, H]] =
      stable(
        for {
          cur    <- current
          top    <- topProof(cur.head)
          target <- at.traverse(u => vkey(u).flatMap(uk => retainedSeq(uk).flatMap(n => requireEntry(n).map(e => (u, uk, n, e._2)))))
          sp <- state.prove(
            q.keys.map(_.bytes),
            q.namespaces.map(_.prefix),
            version(target.fold(cur.seq)(_._3)),
            q.ranges.map { case (f, u) => f.bytes -> u.map(_.bytes) }
          )
          hp <- target.traverse(t => history.prove(List(t._2), Nil, version(cur.seq)))
        } yield VersionedTrieProof(cur.head, top, target.map(t => At[V, H](t._1, Some(t._4))), hp, Some(sp))
      )

    def proveVersion(u: V): F[VersionedTrieProof[V, H]] =
      stable(
        for {
          cur <- current
          top <- topProof(cur.head)
          uk  <- vkey(u)
          s   <- seqOf(uk).flatMap(_.traverse(requireEntry)).map(_.map(_._2))
          hp  <- history.prove(List(uk), Nil, version(cur.seq))
        } yield VersionedTrieProof(cur.head, top, Some(At(u, s)), Some(hp), None)
      )

    /** The latest sequence whose version key is at or before `tk`: a binary search over the dense sequence index. */
    private def atOrBefore(tk: ByteVector, n: Long): F[Option[(ByteVector, Digest[H])]] =
      (1L, n, Option.empty[(ByteVector, Digest[H])]).tailRecM {
        case (lo, hi, best) =>
          if (lo > hi) best.asRight[(Long, Long, Option[(ByteVector, Digest[H])])].pure[F]
          else {
            val mid = lo + (hi - lo) / 2
            requireEntry(mid).map(e => if (after(e._1, tk)) (lo, mid - 1, best).asLeft else (mid + 1, hi, Option(e)).asLeft)
          }
      }

    def proveAsOf(t: V): F[VersionedTrieProof[V, H]] =
      stable(
        for {
          cur   <- current
          top   <- topProof(cur.head)
          tk    <- vkey(t)
          found <- atOrBefore(tk, cur.seq)
          at    <- found.traverse { case (pk, s) => lift(V.decode(pk)).map(p => At[V, H](p, Some(s))) }
          hp    <- history.prove(Nil, Nil, version(cur.seq), List(found.fold(ByteVector.empty)(_._1) -> Some(tk :+ 0x00.toByte)))
        } yield VersionedTrieProof(cur.head, top, at, Some(hp), None)
      )

    def proveVersions(from: V, until: Option[V]): F[VersionedTrieProof[V, H]] =
      stable(
        for {
          cur <- current
          top <- topProof(cur.head)
          fk  <- vkey(from)
          uk  <- until.traverse(vkey)
          hp  <- history.prove(Nil, Nil, version(cur.seq), List(fk -> uk))
        } yield VersionedTrieProof(cur.head, top, None, Some(hp), None)
      )

    // ---- replication

    def delta(v: V): F[Delta[V, H]] =
      stable(
        for {
          vk      <- vkey(v)
          n       <- requireSeq(vk)
          floor   <- values.floor
          _       <- if (floor.value > 0L && n <= floor.value) fail[Unit](VersionedTrieError.NotRetained(versionHex(vk))) else ().pure[F]
          parent  <- headOfSeq(n - 1)
          h       <- headOfSeq(n).flatMap(_.fold(corrupt[Head[V, H]](CorruptionReason.MissingHead(n)))(_.pure[F]))
          changes <- values.changes(version(n))
        } yield
          Delta(
            parent,
            h,
            changes.flatMap(c => c.after.map(c.key -> _).toList).sortBy(_._1),
            changes.filter(_.after.isEmpty).map(_.key).sorted
          )
      )

    def snapshot(chunkEntries: Int): Stream[F, SnapshotChunk[V, H]] = {
      val limit = chunkEntries.max(1).min(VersionedTrie.MaxChunkEntries)
      Stream.eval((revision, current).tupled).flatMap {
        case (rev, cur) =>
          Stream.emit[F, SnapshotChunk[V, H]](SnapshotChunk.Top(cur.head)) ++
          values
            .scan()
            // close a chunk before it would pass the entry or byte limit; one entry always fits (MaxValueBytes)
            .mapAccumulate((0L, 0, 0L)) {
              case ((group, n, bytes), (k, v)) =>
                // the same rule as Snapshot.stateGroups, over a stream
                val size = Snapshot.entryBytes(k, v)
                val next = if (n >= limit || bytes + size > Snapshot.ChunkBudget) (group + 1, 1, size) else (group, n + 1, bytes + size)
                (next, (k, v))
            }
            .groupAdjacentBy(_._1._1)
            .map { case (_, c) => SnapshotChunk.State[V, H](c.toVector.map(_._2)): SnapshotChunk[V, H] } ++
          raw
            .scan(ByteRange(Some(seqKey(1L)), Some(seqKey(cur.seq + 1))))
            .evalMap {
              case (_, b) => decodeEntry(b).flatMap { case (vk, s) => lift(V.decode(vk)).map(u => u -> s) }
            }
            .chunkN(limit)
            .map(c => SnapshotChunk.History[V, H](c.toVector): SnapshotChunk[V, H]) ++
          // the pieces are separate reads: a mutation in between, even one that returns the store to the same sequence,
          // would tear the snapshot, so it is refused instead
          Stream.eval(vkey(cur.head.version).flatMap(was => unchangedSince(rev, Some(was)))).drain
      }
    }

    // ---- restore

    def restore(trusted: Head[V, H], budget: SnapshotBudget, snapshot: Snapshot[V, H]): F[Head[V, H]] =
      lift(Replica.fromSnapshot(trusted, budget, snapshot)).flatMap(install(trusted, _, snapshot))

    /** Stages a replica whose roots are rebuilt, and the snapshot it was rebuilt from, into an empty store. */
    private def install(trusted: Head[V, H], replica: Replica[V, H], snapshot: Snapshot[V, H]): F[Head[V, H]] =
      mutation { rev =>
        for {
          now <- headKey
          _   <- now.traverse_(k => fail[Unit](VersionedTrieError.VersionConflict(None, Some(versionHex(k)))))
          // the base gets the sequence it would have had: one per committed version, so the index is dense and real
          at = version(snapshot.history.size.toLong)
          s     <- state.stageRestore(replica.state, at)
          h     <- history.stageRestore(replica.history, at)
          v     <- values.stageRestore(snapshot.entries, at)
          index <- snapshot.history.zipWithIndex.traverse { case ((u, root), i) => vkey(u).map(indexWrites(i.toLong + 1L, _, root)) }
          _     <- guardedWrite(Revision(rev.guards :+ (seqKey(1L) -> None)), s.batch ++ h.batch ++ v.batch ++ index.combineAll, None)
        } yield trusted
      }

    def restoreFrom(trusted: Head[V, H], budget: SnapshotBudget, chunks: Stream[F, SnapshotChunk[V, H]]): F[Head[V, H]] =
      chunks
        .evalScan(SnapshotReader.start(trusted, budget))((r, c) => lift(r.feed(c)))
        .compile
        .last
        .flatMap(r => lift(r.getOrElse(SnapshotReader.start(trusted, budget)).verified))
        .flatMap { case (replica, snapshot) => install(trusted, replica, snapshot) }

    // ---- retention

    def rollback(to: V): F[Unit] =
      mutation { rev =>
        for {
          cur   <- current
          tk    <- vkey(to)
          n     <- retainedSeq(tk)
          later <- raw.scan(ByteRange(Some(seqKey(n + 1)), Some(seqKey(cur.seq + 1)))).compile.toList
          s     <- state.stageRollback(version(n))
          h     <- history.stageRollback(version(n))
          v     <- values.stageRollback(version(n))
          forget = later.foldMap { case (k, record) => RawBatch.delete(k) ++ RawBatch.delete(byVersion ++ record.take(V.width.toLong)) }
          was <- vkey(cur.head.version)
          // the index records to forget and the stages were all read after `rev`: one revision describes them all
          _ <- guardedWrite(rev, s.batch ++ h.batch ++ v.batch ++ forget, Some(was))
        } yield ()
      }

    def prune(through: V): F[Unit] =
      mutation { rev =>
        for {
          cur <- current
          n   <- vkey(through).flatMap(retainedSeq)
          s   <- state.stagePrune(version(n))
          h   <- history.stagePrune(version(n))
          v   <- values.stagePrune(version(n))
          was <- vkey(cur.head.version)
          _   <- guardedWrite(rev, s.batch ++ h.batch ++ v.batch, Some(was))
        } yield ()
      }
  }
}
