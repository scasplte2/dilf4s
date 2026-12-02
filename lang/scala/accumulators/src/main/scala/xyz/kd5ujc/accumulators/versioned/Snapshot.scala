package xyz.kd5ujc.accumulators.versioned

import cats.syntax.all._

import scala.annotation.{static, tailrec}

import xyz.kd5ujc.accumulators.trie.TrieHashing
import xyz.kd5ujc.accumulators.versioned.VersionedTrie.Head
import xyz.kd5ujc.core.canonical.CanonicalValue.CNull
import xyz.kd5ujc.core.canonical.{CanonicalValue, Cbor, Preview}
import xyz.kd5ujc.core.hash.Digest

import scodec.bits.ByteVector

/** A whole versioned trie as a snapshot carries it: the head, every current entry, and every committed version. */
final case class Snapshot[V, H](head: Head[V, H], entries: List[(StateKey, CanonicalValue)], history: List[(V, Digest[H])])

/**
 * A receiver's budget for one snapshot (docs/specs/versioned-trie.md §7): at most `items` items and `bytes` bytes,
 * totals over the state and the history together, each limit from 0 to [[SnapshotBudget.MaxLimit]]. Only
 * [[SnapshotBudget.of]] and [[SnapshotBudget.Largest]] make one: not a case class, so no `apply`, `copy` or `Mirror`
 * reaches the constructor, and they are static members of this class, so its constructor stays private in the class
 * file (one the companion object called would be public there, open to Java).
 */
final class SnapshotBudget private (val items: Long, val bytes: Long) {
  override def equals(other: Any): Boolean = other match {
    case b: SnapshotBudget => b.items == items && b.bytes == bytes
    case _                 => false
  }
  override def hashCode: Int = (items, bytes).hashCode
  override def toString: String = s"SnapshotBudget($items, $bytes)"
}

object SnapshotBudget {

  /** The largest limit: 2^53 - 1, which every implementation holds exactly. */
  @static val MaxLimit: Long = (1L << 53) - 1L

  /** The largest budget: for a snapshot the caller already trusts to fit, such as its own. */
  @static val Largest: SnapshotBudget = new SnapshotBudget(MaxLimit, MaxLimit)

  /** A limit outside 0 to [[MaxLimit]]. */
  final case class OutOfRange(resource: SnapshotResource, requested: Long)

  @static def of(items: Long, bytes: Long): Either[OutOfRange, SnapshotBudget] =
    if (items < 0L || items > MaxLimit) OutOfRange(SnapshotResource.Items, items).asLeft
    else if (bytes < 0L || bytes > MaxLimit) OutOfRange(SnapshotResource.Bytes, bytes).asLeft
    else new SnapshotBudget(items, bytes).asRight
}

/**
 * One chunk of a snapshot stream (docs/specs/versioned-trie.md §7): the head first, then the current entries in
 * strictly increasing key order, then the committed versions in strictly increasing order, ending with the head
 * version. Each state or history chunk holds 1 to `VersionedTrie.MaxChunkEntries` items.
 */
sealed trait SnapshotChunk[V, H] extends Product with Serializable

object SnapshotChunk {
  final case class Top[V, H](head: Head[V, H]) extends SnapshotChunk[V, H]
  final case class State[V, H](entries: Vector[(StateKey, CanonicalValue)]) extends SnapshotChunk[V, H]
  final case class History[V, H](versions: Vector[(V, Digest[H])]) extends SnapshotChunk[V, H]
}

object Snapshot {

  /**
   * An entry's share of a chunk's encoding: its key and value, and a margin for the record around them. A value over
   * `VersionedTrie.MaxValueBytes`, which the reader refuses, counts as one byte over, so it is never encoded here.
   */
  def entryBytes(k: StateKey, v: CanonicalValue): Long =
    k.bytes.size + math.min(VersionedTrie.valueBytes(v), VersionedTrie.MaxValueBytes + 1) + 16L

  /** The bytes a chunk's entries may take, leaving a margin for the chunk's own framing. */
  val ChunkBudget: Long = VersionedTrie.MaxChunkBytes - 64L

  /**
   * Groups entries greedily: a group closes before it would pass `limit` entries or [[ChunkBudget]] bytes, so every
   * group encodes within `VersionedTrie.MaxChunkBytes`. One entry always fits (`VersionedTrie.MaxValueBytes`).
   */
  def stateGroups(entries: List[(StateKey, CanonicalValue)], limit: Int): List[Vector[(StateKey, CanonicalValue)]] = {
    type Group = Vector[(StateKey, CanonicalValue)]
    entries.foldLeft((Vector.empty[Group], Vector.empty[(StateKey, CanonicalValue)], 0L)) {
      case ((done, current, bytes), entry @ (k, v)) =>
        val size = entryBytes(k, v)
        if (current.nonEmpty && (current.size >= limit || bytes + size > ChunkBudget)) (done :+ current, Vector(entry), size)
        else (done, current :+ entry, bytes + size)
    } match {
      case (done, current, _) => (if (current.isEmpty) done else done :+ current).toList
    }
  }

  /** The chunks of a snapshot: at most `size` items each, and within the wire byte limit. */
  def chunks[V, H](snapshot: Snapshot[V, H], size: Int = VersionedTrie.MaxChunkEntries): List[SnapshotChunk[V, H]] = {
    val n = size.max(1).min(VersionedTrie.MaxChunkEntries)
    (SnapshotChunk.Top[V, H](snapshot.head): SnapshotChunk[V, H]) ::
    stateGroups(snapshot.entries, n).map(es => SnapshotChunk.State[V, H](es): SnapshotChunk[V, H]) ++
    snapshot.history.grouped(n).map(vs => SnapshotChunk.History[V, H](vs.toVector): SnapshotChunk[V, H]).toList
  }

  /**
   * Reads a whole chunk sequence against a trusted head within `budget`: every check of [[SnapshotReader]], then
   * completeness and both roots. Chunks are taken lazily, so none after a refused one is made.
   */
  def read[V: VersionKey, H: TrieHashing](
    trusted: Head[V, H],
    budget:  SnapshotBudget,
    chunks:  LazyList[SnapshotChunk[V, H]]
  ): Either[VersionedTrieError, Replica[V, H]] =
    feedAll(SnapshotReader.start(trusted, budget), chunks).flatMap(_.finish)

  /** Feeds `chunks` in order, stopping at the first refusal without forcing a later chunk. */
  @tailrec
  private[versioned] def feedAll[V, H](
    reader: SnapshotReader[V, H],
    chunks: LazyList[SnapshotChunk[V, H]]
  ): Either[VersionedTrieError, SnapshotReader[V, H]] =
    chunks match {
      case c #:: rest =>
        reader.feed(c) match {
          case Right(next)   => feedAll(next, rest)
          case Left(refusal) => refusal.asLeft
        }
      case _ => reader.asRight
    }

  /** The chunks of a snapshot already in memory, in chunks of at most `VersionedTrie.MaxChunkEntries`, made lazily. */
  private[versioned] def lazyChunks[V, H](trusted: Head[V, H], snapshot: Snapshot[V, H]): LazyList[SnapshotChunk[V, H]] =
    (SnapshotChunk.Top[V, H](trusted): SnapshotChunk[V, H]) #::
    LazyList
      .from(snapshot.entries.grouped(VersionedTrie.MaxChunkEntries))
      .map(es => SnapshotChunk.State[V, H](es.toVector): SnapshotChunk[V, H]) #:::
    LazyList
      .from(snapshot.history.grouped(VersionedTrie.MaxChunkEntries))
      .map(vs => SnapshotChunk.History[V, H](vs.toVector): SnapshotChunk[V, H])
}

/**
 * Checks a snapshot chunk by chunk against a head the caller already trusts, within the caller's budget, so that a
 * malformed, reordered, oversized, over-budget or foreign snapshot is refused at the first chunk that shows it, before
 * it is all received. What needs every entry, the state and history roots, is checked by [[SnapshotReader.finish]],
 * which alone gives the entries, as a replica: no entry is observable before both roots match.
 */
final class SnapshotReader[V, H] private (
  trusted:     Head[V, H],
  budget:      SnapshotBudget,
  items:       Long,
  bytes:       Long,
  stage:       SnapshotReader.Stage,
  lastKey:     Option[ByteVector],
  lastVersion: Option[ByteVector],
  entries:     Vector[(StateKey, CanonicalValue)],
  history:     Vector[(V, Digest[H])]
)(implicit V: VersionKey[V]) {

  import SnapshotReader.Stage

  // not a case class: no accessor, extractor or product element exposes the entries before both roots are rebuilt
  private def copy(
    items:       Long = items,
    bytes:       Long = bytes,
    stage:       Stage = stage,
    lastKey:     Option[ByteVector] = lastKey,
    lastVersion: Option[ByteVector] = lastVersion,
    entries:     Vector[(StateKey, CanonicalValue)] = entries,
    history:     Vector[(V, Digest[H])] = history
  ): SnapshotReader[V, H] =
    new SnapshotReader(trusted, budget, items, bytes, stage, lastKey, lastVersion, entries, history)

  private def malformed[A](reason: SnapshotRefusal): Either[VersionedTrieError, A] =
    VersionedTrieError.Malformed(MalformedReason.Snapshot(reason)).asLeft[A]

  /**
   * The total after a chunk's `amount`, refused when it would pass `limit`. A limit is at most 2^53 - 1 (no budget is
   * made any other way) and a chunk's amount is far below 2^62, so neither `limit - total` nor the sum can overflow.
   */
  private def charge(resource: SnapshotResource, total: Long, amount: Long, limit: Long): Either[VersionedTrieError, Long] =
    Either.cond(
      amount <= limit - total,
      total + amount,
      VersionedTrieError.TooLarge(LimitSubject.SnapshotTotal(resource, total + amount), limit)
    )

  private def sized(n: Int, what: SnapshotPart): Either[VersionedTrieError, Unit] =
    if (n < 1 || n > VersionedTrie.MaxChunkEntries) malformed(SnapshotRefusal.ChunkSize(what, n, VersionedTrie.MaxChunkEntries))
    else ().asRight

  /**
   * Keys in strictly increasing order, retaining typed details of the first out-of-order pair.
   */
  private def increasing(
    previous: Option[ByteVector],
    keys:     Vector[ByteVector],
    refusal:  (ByteVector, ByteVector) => SnapshotRefusal
  ): Either[VersionedTrieError, Unit] =
    (previous.toVector ++ keys).sliding(2).toVector.traverse_ {
      case Vector(a, b) if Cbor.compareBytes(a, b) >= 0 => malformed[Unit](refusal(a, b))
      case _                                            => ().asRight[VersionedTrieError]
    }

  def feed(chunk: SnapshotChunk[V, H]): Either[VersionedTrieError, SnapshotReader[V, H]] =
    (stage, chunk) match {
      case (Stage.Head, SnapshotChunk.Top(head)) =>
        Either.cond(
          head == trusted,
          copy(stage = Stage.State),
          VersionedTrieError.Malformed(MalformedReason.Snapshot(SnapshotRefusal.UntrustedHead))
        )
      case (Stage.Head, _)           => malformed(SnapshotRefusal.MissingInitialHead)
      case (_, SnapshotChunk.Top(_)) => malformed(SnapshotRefusal.RepeatedHead)
      case (Stage.State, SnapshotChunk.State(es)) =>
        for {
          _  <- sized(es.size, SnapshotPart.State)
          is <- charge(SnapshotResource.Items, items, es.size.toLong, budget.items)
          _ <- es.traverse_ {
            case (k, v) => if (v == CNull) malformed[Unit](SnapshotRefusal.NullValue(k.preview)) else VersionedTrie.checkValue(k, v)
          }
          keys = es.map(_._1.bytes)
          _ <- increasing(lastKey, keys, (a, b) => SnapshotRefusal.KeysOutOfOrder(Preview.of(a.toHex), Preview.of(b.toHex)))
          // each value is within MaxValueBytes, which checkValue has just shown, so valueBytes is its exact length
          bs <- charge(
            SnapshotResource.Bytes,
            bytes,
            es.foldLeft(0L) { case (n, (k, v)) => n + k.bytes.size + VersionedTrie.valueBytes(v) },
            budget.bytes
          )
        } yield copy(items = is, bytes = bs, lastKey = keys.lastOption.orElse(lastKey), entries = entries ++ es)
      case (Stage.Done, _)                         => malformed(SnapshotRefusal.AfterHeadVersion)
      case (Stage.History, SnapshotChunk.State(_)) => malformed(SnapshotRefusal.StateAfterHistory)
      case (_, SnapshotChunk.History(vs)) =>
        for {
          _    <- sized(vs.size, SnapshotPart.History)
          is   <- charge(SnapshotResource.Items, items, vs.size.toLong, budget.items)
          keys <- vs.traverse { case (u, _) => V.keyOf(u) }
          hk   <- V.keyOf(trusted.version)
          _    <- increasing(lastVersion, keys, SnapshotRefusal.VersionsOutOfOrder(_, _))
          // the head version may only come last, and with the head's state root
          _ <- keys.zip(vs).traverse_ {
            case (k, (_, s)) =>
              if (Cbor.compareBytes(k, hk) > 0) malformed[Unit](SnapshotRefusal.VersionAfterHead(k))
              else if (k == hk && s != trusted.stateRoot) malformed[Unit](SnapshotRefusal.WrongHeadStateRoot)
              else ().asRight[VersionedTrieError]
          }
          bs <- charge(
            SnapshotResource.Bytes,
            bytes,
            keys.zip(vs).foldLeft(0L) { case (n, (k, (_, s))) => n + k.size + s.bytes.size },
            budget.bytes
          )
        } yield
          copy(
            items = is,
            bytes = bs,
            stage = if (keys.lastOption.contains(hk)) Stage.Done else Stage.History,
            lastVersion = keys.lastOption.orElse(lastVersion),
            history = history ++ vs
          )
    }

  /**
   * The replica, once the history has reached the head version and the entries and versions rebuild the trusted state
   * root and history root.
   */
  def finish(implicit T: TrieHashing[H]): Either[VersionedTrieError, Replica[V, H]] = verified.map(_._1)

  /** [[finish]], with the snapshot it has checked, for a store to stage. */
  private[versioned] def verified(implicit T: TrieHashing[H]): Either[VersionedTrieError, (Replica[V, H], Snapshot[V, H])] =
    verifiedIn(Replica.keyOrder)

  /** [[verified]] with the replica's values in `order` (the test seam of `Replica.emptyIn`). */
  private[versioned] def verifiedIn(
    order: Ordering[StateKey]
  )(implicit T: TrieHashing[H]): Either[VersionedTrieError, (Replica[V, H], Snapshot[V, H])] =
    if (stage == Stage.Done) {
      val snapshot = Snapshot(trusted, entries.toList, history.toList)
      Replica.rebuild(trusted, snapshot, order).map(_ -> snapshot)
    } else malformed(SnapshotRefusal.IncompleteHistory)
}

object SnapshotReader {

  sealed trait Stage extends Product with Serializable

  object Stage {
    case object Head extends Stage
    case object State extends Stage
    case object History extends Stage
    case object Done extends Stage
  }

  def start[V: VersionKey, H](trusted: Head[V, H], budget: SnapshotBudget): SnapshotReader[V, H] =
    new SnapshotReader(trusted, budget, 0L, 0L, Stage.Head, None, None, Vector.empty, Vector.empty)
}
