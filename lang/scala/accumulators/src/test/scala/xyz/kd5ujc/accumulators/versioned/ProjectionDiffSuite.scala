package xyz.kd5ujc.accumulators.versioned

import java.util.concurrent.atomic.AtomicLong

import cats.syntax.all._

import scala.collection.immutable.TreeMap

import xyz.kd5ujc.accumulators.versioned.Harness.{attempt, fresh}
import xyz.kd5ujc.core.canonical.CanonicalValue
import xyz.kd5ujc.core.hash.Digest
import xyz.kd5ujc.storage.{Batch, Op}

import scodec.bits.ByteVector
import weaver.SimpleIOSuite

/**
 * A state key is a string, and Java's `String.hashCode` is trivially collidable (every combination of "ak" and "c-"
 * blocks has one hash code), so a view's states, and the entries a state root is computed from, are sorted maps.
 * Nothing here measures time: the states compare keys through a counting order, diffing them stays within O(n log n)
 * comparisons, and a state root reads its entries once, in order, comparing none.
 */
object ProjectionDiffSuite extends SimpleIOSuite {

  private val K = 10

  private def key(s: String): StateKey = Harness.get(StateKey.parse(s))

  /** `2^K` keys whose strings share one Java hash code. */
  private val keys: Vector[StateKey] =
    (1 to K).foldLeft(Vector(""))((acc, _) => acc.flatMap(s => Vector(s + "ak", s + "c-"))).map(s => key(s"k/k$s"))

  final private class Counting extends Ordering[StateKey] {
    val comparisons: AtomicLong = new AtomicLong
    def compare(a: StateKey, b: StateKey): Int = { comparisons.incrementAndGet(); StateKey.stateKeyOrdering.compare(a, b) }
  }

  /** `ceil(log2 (n + 1))`. */
  private def log2(n: Int): Long = 64L - java.lang.Long.numberOfLeadingZeros(n.toLong)

  pureTest("diff: O(n log n) comparisons over colliding keys, and exactly the removes and puts between the states") {
    val order = new Counting
    val prev = TreeMap.from(keys.zipWithIndex.map { case (k, i) => k -> CanonicalValue.CInt(i) })(using order)
    // a third removed, a third changed, a third kept, and as many new keys
    val next = TreeMap.from(keys.zipWithIndex.collect {
      case (k, i) if i % 3 == 1 => k -> CanonicalValue.CInt(-i)
      case (k, i) if i % 3 == 2 => k -> CanonicalValue.CInt(i)
    } ++ keys.map(k => key(s"${k.value}/new") -> CanonicalValue.CInt(0)))(using order)
    val before = order.comparisons.get
    val batch = Projection.diff(prev, next)
    val comparisons = order.comparisons.get - before
    val n = prev.size + next.size
    val removed = keys.zipWithIndex.collect { case (k, i) if i % 3 == 0 => k }.sorted
    val changed = keys.zipWithIndex.collect { case (k, i) if i % 3 == 1 => k } ++ keys.map(k => key(s"${k.value}/new"))
    expect(keys.map(_.value.hashCode).distinct.size == 1, "the keys' strings share one hash code")
      .and(expect(comparisons >= n.toLong, s"$comparisons comparisons for $n entries; a hashed lookup makes none"))
      .and(expect(comparisons <= 2L * n * (2L * log2(n) + 1L), s"$comparisons comparisons for $n entries"))
      .and(expect.same(removed.toList, batch.ops.collect { case Op.Delete(k) => k }.toList))
      .and(expect.same(changed.sorted.toList, batch.ops.collect { case Op.Put(k, _) => k }.toList))
      .and(expect.same(Batch.empty[StateKey, CanonicalValue], Projection.diff(prev, prev)))
  }

  test("stateRoot and verifyAgainst over colliding keys: a sorted state built in O(n log n), read with no comparison") {
    val order = new Counting
    val state = TreeMap.from(keys.zipWithIndex.map { case (k, i) => k -> CanonicalValue.CInt(i) })(using order)
    val built = order.comparisons.get
    val n = state.size
    attempt { implicit h =>
      fresh.flatMap { case (_, store) => store.commit(None, 1L, Batch.puts(state)) }
    }.map { committed =>
      val other = state.updated(keys(7), CanonicalValue.CInt(-1))
      val before = order.comparisons.get
      val root = Projection.stateRoot[Harness.H](state)
      val verified = committed.map(head => Projection.verifyAgainst[Harness.H](state, head.stateRoot))
      val changed = committed.map(head => Projection.verifyAgainst[Harness.H](other, head.stateRoot))
      val reading = order.comparisons.get - before
      expect(keys.map(_.value.hashCode).distinct.size == 1, "the keys' strings share one hash code")
        .and(expect(built >= n - 1L, s"building the state made $built comparisons for $n keys; a hashed map makes none"))
        .and(expect(built <= n * (2L * log2(n) + 1L), s"building the state made $built comparisons for $n keys"))
        .and(expect(reading == 0L, s"stateRoot and verifyAgainst made $reading comparisons; they read the entries in order"))
        .and(expect.same(committed.map(_.stateRoot), root))
        .and(expect.same(Right(Right(())), verified))
        .and(
          expect.same(
            (committed, Projection.stateRoot[Harness.H](other)).mapN { (head, recomputed) =>
              Left(VersionedTrieError.RootMismatch(VtRootComponent.State, Some(head.stateRoot.bytes), Some(recomputed.bytes)))
            },
            changed
          )
        )
    }
  }

  pureTest("a projection mismatch holds a detached copy of the trusted root, never a view of the caller's buffer") {
    val state = TreeMap(key("a/b") -> CanonicalValue.CInt(1))
    val buffer = Array.fill[Byte](1 << 16)(7)
    val trusted = Harness.get(Digest.fromBytes[Harness.H](ByteVector.view(buffer).slice(1024L, 1056L)))
    val refused = Projection.verifyAgainst[Harness.H](state, trusted)
    // the caller reuses its buffer after the refusal: the refusal must not change with it
    buffer.update(1024, 8.toByte)
    expect.same(
      Projection
        .stateRoot[Harness.H](state)
        .map(r => Left(VersionedTrieError.RootMismatch(VtRootComponent.State, Some(ByteVector.fill(32)(7)), Some(r.bytes)))),
      Right(refused)
    )
  }
}
