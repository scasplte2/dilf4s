package xyz.kd5ujc.accumulators.merkle

import java.nio.charset.StandardCharsets.UTF_8

import cats.effect.{IO, Ref}
import cats.mtl.{Handle, Raise}
import cats.syntax.all._

import xyz.kd5ujc.core.hash.{Digest, Sha256}
import xyz.kd5ujc.storage.{CorruptionReason, KeyCodec, Namespace, RawBatch, RawStore, StoreError, WatchedRawStore}
import xyz.kd5ujc.test.fixture

import scodec.bits.ByteVector
import weaver.SimpleIOSuite

/**
 * A persistent log's reads take the state record and then several nodes. Another writer's `update`, `prepend`,
 * `remove` or `append`, landed between those reads by a [[WatchedRawStore]], must refuse the read with the version
 * conflict of the two generations rather than answer from two trees or report corruption.
 */
object MerkleLogStableReadSuite extends SimpleIOSuite {

  implicit private val m: MerkleHashing[Sha256] = MerkleHashing.tagged[Sha256]

  sealed private trait Failure
  final private case class Store(e: StoreError) extends Failure
  final private case class Tree(e: MerkleError) extends Failure

  private def run[A](f: (Handle[IO, StoreError], Raise[IO, MerkleError]) => IO[A]): IO[Either[Failure, A]] =
    Handle
      .allowF[IO, StoreError] { rs =>
        Handle.allowF[IO, MerkleError](rm => f(rs, rm).map(_.asRight[Failure])).rescue(e => IO.pure(Tree(e).asLeft[A]))
      }
      .rescue(e => IO.pure(Store(e).asLeft[A]))

  private def leaf(i: Int): Digest[Sha256] = m.leaf(ByteVector.fromInt(i))

  private val nodes = Namespace("log/node").fixture.prefix
  private val stateRecord = Namespace("log/meta").fixture.prefix ++ ByteVector("state".getBytes(UTF_8))
  private def node(level: Int, index: Long): ByteVector = nodes ++ KeyCodec[(Int, Long)].encode((level, index))

  private type Log = MerkleLog[IO, Sha256]

  /** A reader over the watched backend and a writer over the same backend, at seven leaves and generation 1. */
  private def logs(implicit rs: Handle[IO, StoreError], rm: Raise[IO, MerkleError]): IO[(WatchedRawStore, Log, Log)] =
    for {
      base   <- RawStore.inMemory[IO]
      raw    <- WatchedRawStore(base)
      reader <- MerkleLog.persistent[IO, Sha256](raw, "log")
      writer <- MerkleLog.persistent[IO, Sha256](base, "log")
      _      <- writer.append((0 until 7).toList.map(leaf))
    } yield (raw, reader, writer)

  /**
   * The read's outcome while the writer raced it, the `(write, writeIf)` calls the reader had then made, and the same
   * read once the writer is done.
   */
  private def raced[A](hook: (WatchedRawStore, Log) => IO[Unit])(
    read: Log => IO[A]
  ): IO[Either[Failure, (Either[StoreError, A], (Int, Int), A)]] =
    run { (rs, rm) =>
      given Handle[IO, StoreError] = rs
      given Raise[IO, MerkleError] = rm
      for {
        s      <- logs
        _      <- hook(s._1, s._3)
        first  <- rs.attempt(read(s._2))
        writes <- s._1.writes
        second <- read(s._2)
      } yield (first, writes, second)
    }

  private def tree(leaves: List[Digest[Sha256]]): MerkleTree[Sha256] = MerkleTree.fromLeafHashes[Sha256](leaves)

  test("a root read between two updates is refused, not assembled from nodes of two trees") {
    // the root of seven leaves is nodes (2,0), (1,2) and (0,6); both updates land once (2,0) has been read
    raced((raw, w) => raw.beforeNextGetOf(node(0, 6L), w.update(0L, leaf(90)) >> w.update(6L, leaf(96))))(_.root).map { result =>
      val now = tree(List(90, 1, 2, 3, 4, 5, 96).map(leaf))
      expect.same(Right((Left(StoreError.VersionConflict(1L, 3L)), now.root)), result.map(r => (r._1, r._3)))
    }
  }

  test("a root read that loses a node to a racing remove is a version conflict, not corruption") {
    // the remove rewrites the log at six leaves and deletes node (0,6) before the read reaches it
    raced((raw, w) => raw.beforeNextGetOf(node(0, 6L), w.remove(0L)))(_.root).map { result =>
      val now = tree((1 until 7).toList.map(leaf))
      expect.same(Right((Left(StoreError.VersionConflict(1L, 2L)), now.root)), result.map(r => (r._1, r._3)))
    }
  }

  test("a root read raced by an append is refused too: the state record does not say which write moved it") {
    raced((raw, w) => raw.beforeNextGetOf(node(0, 6L), w.append(List(leaf(7)))))(_.root).map { result =>
      val now = tree((0 until 8).toList.map(leaf))
      expect.same(Right((Left(StoreError.VersionConflict(1L, 2L)), now.root)), result.map(r => (r._1, r._3)))
    }
  }

  test("an inclusion proof read across a prepend is refused; the next one verifies against the new root") {
    // leaf 6 of seven is proven by nodes (1,2) and (2,0); the prepend rewrites every node before (2,0) is read
    raced((raw, w) => raw.beforeNextGetOf(node(2, 0L), w.prepend(List(leaf(70)))))(_.inclusionProof(6L)).map { result =>
      val now = tree((70 :: (0 until 7).toList).map(leaf))
      expect
        .same(Right((Left(StoreError.VersionConflict(1L, 2L)), now.inclusionProof(6L))), result.map(r => (r._1, r._3.asRight[MerkleError])))
        .and(expect(result.exists(r => MerkleVerifier.inclusion(now.root, leaf(5), r._3).isRight), "the new proof verifies"))
    }
  }

  test("a consistency proof read between two updates is refused; the next one is the new tree's") {
    // sizes 4 and 7 are proven by nodes (1,2) and (0,6); both updates land once (1,2) has been read
    raced((raw, w) => raw.beforeNextGetOf(node(0, 6L), w.update(4L, leaf(94)) >> w.update(6L, leaf(96))))(_.consistencyProof(4L)).map {
      result =>
        val now = tree(List(0, 1, 2, 3, 94, 5, 96).map(leaf))
        expect.same(
          Right((Left(StoreError.VersionConflict(1L, 3L)), now.consistencyProof(4L))),
          result.map(r => (r._1, r._3.asRight[MerkleError]))
        )
    }
  }

  test("a leaf read that loses its node to a racing remove is a version conflict, not corruption") {
    // the last leaf of seven is node (0,6), which the remove deletes; the last leaf of the six left is the old leaf 6
    raced((raw, w) => raw.beforeNextGetOf(node(0, 6L), w.remove(0L)))(log => log.size.flatMap(n => log.leafHash(n - 1))).map { result =>
      expect.same(Right((Left(StoreError.VersionConflict(1L, 2L)), leaf(6))), result.map(r => (r._1, r._3)))
    }
  }

  test("a leaf listing read across a prepend is refused, not cut from the new leaves at the old size") {
    raced((raw, w) => raw.beforeNextScanOf(nodes, w.prepend(List(leaf(70)))))(_.leaves.compile.toList).map { result =>
      expect.same(
        Right((Left(StoreError.VersionConflict(1L, 2L)), (70 :: (0 until 7).toList).map(leaf))),
        result.map(r => (r._1, r._3))
      )
    }
  }

  test("an update whose node reads lose a record to racing removes is a version conflict, and writes nothing") {
    // updating leaf 5 of seven reads its sibling (0,4); three removes leave four leaves, so that node is gone
    raced((raw, w) => raw.beforeNextGetOf(node(0, 4L), w.remove(0L) >> w.remove(0L) >> w.remove(0L)))(log =>
      log.size.flatMap(n => log.update(n - 2, leaf(95))) >> log.root
    ).map { result =>
      // the refused update reached no write; the second run updates leaf 2 of the four leaves the removes left
      val now = tree(List(3, 4, 95, 6).map(leaf))
      expect.same(Right((Left(StoreError.VersionConflict(1L, 4L)), (0, 0), now.root)), result)
    }
  }

  /** Counts every later point read of the state record: each hook runs once, so it arms the next. */
  private def countStateReads(raw: WatchedRawStore, count: Ref[IO, Int]): IO[Unit] =
    raw.beforeNextGetOf(stateRecord, count.update(_ + 1) >> countStateReads(raw, count))

  test("an update that read nothing a racing update changed is refused by its one compare-and-write, as that finds it") {
    run { (rs, rm) =>
      given Handle[IO, StoreError] = rs
      given Raise[IO, MerkleError] = rm
      for {
        s     <- logs
        count <- IO.ref(0)
        // the racing update of leaf 0 leaves node (0,4) alone: the reads succeed and the guarded write is what refuses.
        // The state record is read once before this point, as the guard, and counted from here on
        _       <- s._1.beforeNextGetOf(node(0, 4L), s._3.update(0L, leaf(90)) >> countStateReads(s._1, count))
        refused <- rs.attempt(s._2.update(5L, leaf(95)))
        writes  <- s._1.writes
        reads   <- count.get
        root    <- s._2.root
      } yield (refused, writes, reads, root)
    }.map { result =>
      // one compare-and-write, then one read of the state record to report the conflict: nothing rereads it after that
      val now = tree(List(90, 1, 2, 3, 4, 5, 6).map(leaf))
      expect.same(Right((Left(StoreError.VersionConflict(1L, 2L)), (0, 1), 1, now.root)), result)
    }
  }

  test("a remove is judged on the state its write is guarded on, not on one another writer's remove made since") {
    run { (rs, rm) =>
      given Handle[IO, StoreError] = rs
      given Raise[IO, MerkleError] = rm
      for {
        s <- logs
        // the first read of the state record is the remove's guard, at seven leaves; the racing remove lands just
        // before the next read of it, so a remove that took its size from a second read would find index 6 out of range
        _       <- s._1.beforeNextGetOf(stateRecord, s._1.beforeNextGetOf(stateRecord, s._3.remove(0L)))
        refused <- rs.attempt(s._2.remove(6L))
        writes  <- s._1.writes
        root    <- s._2.root
      } yield (refused, writes, root)
    }.map { result =>
      val now = tree((1 until 7).toList.map(leaf))
      expect.same(Right((Left(StoreError.VersionConflict(1L, 2L)), (0, 0), now.root)), result)
    }
  }

  test("a leaf listing cut short by its consumer emits nothing across a prepend") {
    run { (rs, rm) =>
      given Handle[IO, StoreError] = rs
      given Raise[IO, MerkleError] = rm
      for {
        s       <- logs
        emitted <- IO.ref(0)
        _       <- s._1.beforeNextScanOf(nodes, s._3.prepend(List(leaf(70))))
        seven   <- rs.attempt(s._2.leaves.evalTap(_ => emitted.update(_ + 1)).take(7).compile.toList)
        first   <- emitted.get
        _       <- s._1.beforeNextScanOf(nodes, s._3.prepend(List(leaf(71))))
        one     <- rs.attempt(s._2.leaves.evalTap(_ => emitted.update(_ + 1)).head.compile.toList)
        second  <- emitted.get
        after   <- s._2.leaves.take(2).compile.toList
      } yield (seven, first, one, second, after)
    }.map { result =>
      expect.same(
        Right((Left(StoreError.VersionConflict(1L, 2L)), 0, Left(StoreError.VersionConflict(2L, 3L)), 0, List(71, 70).map(leaf))),
        result
      )
    }
  }

  test("a malformed node keeps its corruption cause when an unrelated write moves the generation") {
    val malformed = ByteVector(1)
    val cause = Digest.fromBytes[Sha256](malformed).left.toOption
    def corrupted(at: ByteVector, racing: Log => IO[Unit])(
      use: Log => IO[Unit]
    ): IO[Either[Failure, (Either[StoreError, Unit], (Int, Int))]] =
      run { (rs, rm) =>
        given Handle[IO, StoreError] = rs
        given Raise[IO, MerkleError] = rm
        for {
          s      <- logs
          _      <- s._1.underlyingStore.write(RawBatch.put(at, malformed))
          _      <- s._1.beforeNextGetOf(at, racing(s._3))
          result <- rs.attempt(use(s._2))
          writes <- s._1.writes
        } yield (result, writes)
      }
    (
      // updating leaf 1 reads its sibling (0,0); the racing update of leaf 6 reads and writes no node above it
      corrupted(node(0, 0L), _.update(6L, leaf(96)))(_.update(1L, leaf(91))),
      // the root reads (1,2); the racing update of leaf 0 rewrites (0,0), (1,0) and (2,0) only
      corrupted(node(1, 2L), _.update(0L, leaf(90)))(_.root.void)
    ).mapN { (update, root) =>
      val expected = cause.map(e => (StoreError.Corrupt(CorruptionReason.Hash(e)).asLeft[Unit], (0, 0)))
      expect(cause.isDefined, "one byte is not a digest")
        .and(expect.same(expected.map(_.asRight[Failure]), Option(update)))
        .and(expect.same(expected.map(_.asRight[Failure]), Option(root)))
    }
  }

  test("undisturbed reads answer from one generation") {
    run { (rs, rm) =>
      given Handle[IO, StoreError] = rs
      given Raise[IO, MerkleError] = rm
      for {
        s    <- logs
        root <- s._2.root
        inc  <- s._2.inclusionProof(6L)
        con  <- s._2.consistencyProof(4L)
        all  <- s._2.leaves.compile.toList
        five <- s._2.leafHash(5L)
      } yield (root, inc, con, all, five)
    }.map { result =>
      val now = tree((0 until 7).toList.map(leaf))
      val expected =
        (now.inclusionProof(6L), now.consistencyProof(4L)).mapN((inc, con) => (now.root, inc, con, now.leafHashes.toList, leaf(5)))
      expect.same(expected.leftMap(Tree(_): Failure), result)
    }
  }
}
