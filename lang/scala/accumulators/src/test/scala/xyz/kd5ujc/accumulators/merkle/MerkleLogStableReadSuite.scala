package xyz.kd5ujc.accumulators.merkle

import cats.effect.IO
import cats.mtl.{Handle, Raise}
import cats.syntax.all._

import xyz.kd5ujc.core.hash.{Digest, Sha256}
import xyz.kd5ujc.storage.{KeyCodec, Namespace, RawStore, StoreError, WatchedRawStore}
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

  /** The read's refusal while the writer raced it, then the same read once the writer is done. */
  private def raced[A](hook: (WatchedRawStore, Log) => IO[Unit])(read: Log => IO[A]): IO[Either[Failure, (Either[StoreError, A], A, Log)]] =
    run { (rs, rm) =>
      given Handle[IO, StoreError] = rs
      given Raise[IO, MerkleError] = rm
      for {
        s      <- logs
        _      <- hook(s._1, s._3)
        first  <- rs.attempt(read(s._2))
        second <- read(s._2)
      } yield (first, second, s._3)
    }

  private def tree(leaves: List[Digest[Sha256]]): MerkleTree[Sha256] = MerkleTree.fromLeafHashes[Sha256](leaves)

  test("a root read between two updates is refused, not assembled from nodes of two trees") {
    // the root of seven leaves is nodes (2,0), (1,2) and (0,6); both updates land once (2,0) has been read
    raced((raw, w) => raw.beforeNextGetOf(node(0, 6L), w.update(0L, leaf(90)) >> w.update(6L, leaf(96))))(_.root).map { result =>
      val now = tree(List(90, 1, 2, 3, 4, 5, 96).map(leaf))
      expect.same(Right((Left(StoreError.VersionConflict(1L, 3L)), now.root)), result.map(r => (r._1, r._2)))
    }
  }

  test("a root read that loses a node to a racing remove is a version conflict, not corruption") {
    // the remove rewrites the log at six leaves and deletes node (0,6) before the read reaches it
    raced((raw, w) => raw.beforeNextGetOf(node(0, 6L), w.remove(0L)))(_.root).map { result =>
      val now = tree((1 until 7).toList.map(leaf))
      expect.same(Right((Left(StoreError.VersionConflict(1L, 2L)), now.root)), result.map(r => (r._1, r._2)))
    }
  }

  test("a root read raced by an append is refused too: the state record does not say which write moved it") {
    raced((raw, w) => raw.beforeNextGetOf(node(0, 6L), w.append(List(leaf(7)))))(_.root).map { result =>
      val now = tree((0 until 8).toList.map(leaf))
      expect.same(Right((Left(StoreError.VersionConflict(1L, 2L)), now.root)), result.map(r => (r._1, r._2)))
    }
  }

  test("an inclusion proof read across a prepend is refused; the next one verifies against the new root") {
    // leaf 6 of seven is proven by nodes (1,2) and (2,0); the prepend rewrites every node before (2,0) is read
    raced((raw, w) => raw.beforeNextGetOf(node(2, 0L), w.prepend(List(leaf(70)))))(_.inclusionProof(6L)).map { result =>
      val now = tree((70 :: (0 until 7).toList).map(leaf))
      expect
        .same(Right((Left(StoreError.VersionConflict(1L, 2L)), now.inclusionProof(6L))), result.map(r => (r._1, r._2.asRight[MerkleError])))
        .and(expect(result.exists(r => MerkleVerifier.inclusion(now.root, leaf(5), r._2).isRight), "the new proof verifies"))
    }
  }

  test("a consistency proof read between two updates is refused; the next one is the new tree's") {
    // sizes 4 and 7 are proven by nodes (1,2) and (0,6); both updates land once (1,2) has been read
    raced((raw, w) => raw.beforeNextGetOf(node(0, 6L), w.update(4L, leaf(94)) >> w.update(6L, leaf(96))))(_.consistencyProof(4L)).map {
      result =>
        val now = tree(List(0, 1, 2, 3, 94, 5, 96).map(leaf))
        expect.same(
          Right((Left(StoreError.VersionConflict(1L, 3L)), now.consistencyProof(4L))),
          result.map(r => (r._1, r._2.asRight[MerkleError]))
        )
    }
  }

  test("a leaf read that loses its node to a racing remove is a version conflict, not corruption") {
    // the last leaf of seven is node (0,6), which the remove deletes; the last leaf of the six left is the old leaf 6
    raced((raw, w) => raw.beforeNextGetOf(node(0, 6L), w.remove(0L)))(log => log.size.flatMap(n => log.leafHash(n - 1))).map { result =>
      expect.same(Right((Left(StoreError.VersionConflict(1L, 2L)), leaf(6))), result.map(r => (r._1, r._2)))
    }
  }

  test("a leaf listing read across a prepend is refused, not cut from the new leaves at the old size") {
    raced((raw, w) => raw.beforeNextScanOf(nodes, w.prepend(List(leaf(70)))))(_.leaves.compile.toList).map { result =>
      expect.same(
        Right((Left(StoreError.VersionConflict(1L, 2L)), (70 :: (0 until 7).toList).map(leaf))),
        result.map(r => (r._1, r._2))
      )
    }
  }

  test("an update whose node reads lose a record to racing removes is a version conflict, and writes nothing") {
    // updating leaf 5 of seven reads its sibling (0,4); three removes leave four leaves, so that node is gone
    raced((raw, w) => raw.beforeNextGetOf(node(0, 4L), w.remove(0L) >> w.remove(0L) >> w.remove(0L)))(log =>
      log.size.flatMap(n => log.update(n - 2, leaf(95))) >> log.root
    ).flatMap { result =>
      result.traverse(r => r._3.size.map(size => (r._1.void, r._2, size))).map { outcome =>
        // the refused update wrote nothing: the second run updates leaf 2 of the four leaves the removes left
        val now = tree(List(3, 4, 95, 6).map(leaf))
        expect.same(Right((Left(StoreError.VersionConflict(1L, 4L)), now.root, 4L)), outcome)
      }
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
