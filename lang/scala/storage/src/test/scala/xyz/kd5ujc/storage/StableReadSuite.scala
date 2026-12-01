package xyz.kd5ujc.storage

import cats.effect.IO
import cats.mtl.Handle
import cats.syntax.all._

import xyz.kd5ujc.core.canonical.Codec
import xyz.kd5ujc.test.fixture

import scodec.bits.ByteVector
import weaver.SimpleIOSuite

/**
 * A read of a past version takes several backend reads. Another writer's mutation landing between them, placed there
 * by a [[WatchedRawStore]], must refuse the read rather than mix two states.
 */
object StableReadSuite extends SimpleIOSuite {

  implicit private val intValue: ValueCodec[Int] = ValueCodec.fromCodec(Codec.intIn(Int.MinValue, Int.MaxValue))

  private def attempt[A](f: Handle[IO, StoreError] => IO[A]): IO[Either[StoreError, A]] =
    Handle.allowF[IO, StoreError](h => f(h).map(_.asRight[StoreError])).rescue(e => IO.pure(e.asLeft[A]))

  private val data = Namespace("vs/data").fixture.prefix
  private val hist = Namespace("vs/hist").fixture.prefix

  private def v(n: Long): Version = Version.unsafe(n)

  /** A store at version 1 holding `1 -> 10`, a second instance over the same backend, and the watched backend. */
  private def stores(
    implicit h: Handle[IO, StoreError]
  ): IO[(WatchedRawStore, VersionedStore[IO, Int, Int], VersionedStore[IO, Int, Int])] =
    for {
      base   <- RawStore.inMemory[IO]
      raw    <- WatchedRawStore(base)
      reader <- VersionedStore.make[IO, Int, Int](raw, "vs")
      writer <- VersionedStore.make[IO, Int, Int](base, "vs")
      _      <- writer.commit(v(0L), Batch.put(1, 10))
    } yield (raw, reader, writer)

  test("a commit landing between the history scan and the latest-value read refuses the read") {
    attempt { implicit h =>
      for {
        s <- stores
        // the scan finds no change after version 1, then version 2 rewrites the key before its latest value is read
        _      <- s._1.beforeNextGetOf(data, s._3.commit(v(1L), Batch.put(1, 20)).void)
        raced  <- h.attempt(s._2.getAt(1, v(1L)))
        after1 <- s._2.getAt(1, v(1L))
        after2 <- s._2.getAt(1, v(2L))
      } yield (raced, after1, after2)
    }.map(result => expect.same(Right((Left(StoreError.VersionConflict(1L, 2L)), Some(10), Some(20))), result))
  }

  test("a prune landing before the history scan refuses the read of a version it discarded") {
    attempt { implicit h =>
      for {
        s <- stores
        _ <- s._3.commit(v(1L), Batch.put(1, 20))
        _ <- s._3.commit(v(2L), Batch.put(1, 30))
        // version 1 is readable when the read starts; the prune then deletes the history entry that held its value
        _      <- s._1.beforeNextScanOf(hist, s._3.prune(v(2L)))
        raced  <- h.attempt(s._2.getAt(1, v(1L)))
        pruned <- h.attempt(s._2.getAt(1, v(1L)))
        kept   <- s._2.getAt(1, v(2L))
      } yield (raced, pruned, kept)
    }.map(result => expect.same(Right((Left(StoreError.VersionConflict(3L, 3L)), Left(StoreError.Pruned(1L, 2L)), Some(20))), result))
  }

  test("a rollback and recommit that return the store to its version while a read runs refuse the read") {
    attempt { implicit h =>
      for {
        s <- stores
        _ <- s._3.commit(v(1L), Batch.put(2, 5))
        // version 2 is replaced by a different version 2: the generation is compared, so an equal version is no match
        _     <- s._1.beforeNextGetOf(data, s._3.rollback(v(1L)) >> s._3.commit(v(1L), Batch.put(1, 20)).void)
        raced <- h.attempt(s._2.getAt(1, v(2L)))
        now   <- s._2.getAt(1, v(2L))
      } yield (raced, now)
    }.map(result => expect.same(Right((Left(StoreError.VersionConflict(2L, 2L)), Some(20))), result))
  }

  test("bytes a racing commit wrote are not decoded: the read is the conflict, not that value's decoding failure") {
    attempt { implicit h =>
      for {
        s     <- stores
        bytes <- VersionedStore.make[IO, Int, ByteVector](s._1.underlyingStore, "vs")
        // another writer, with another value codec, puts bytes the reader cannot decode where it is about to read
        _      <- s._1.beforeNextGetOf(data, bytes.commit(v(1L), Batch.put(1, ByteVector(0xff))).void)
        raced  <- h.attempt(s._2.getAt(1, v(1L)))
        after1 <- s._2.getAt(1, v(1L))
        after2 <- h.attempt(s._2.getAt(1, v(2L)))
      } yield (raced, after1, after2)
    }.map { result =>
      // once the commit has landed, version 2 holds those bytes, and reading it is the codec's own refusal of them
      val undecodable: Either[StoreError, Option[Int]] = intValue.decode(ByteVector(0xff)).map(Option(_))
      expect(undecodable.left.exists(_.kind == StoreErrorKind.Encoding), s"the fixture bytes must not decode: $undecodable")
        .and(expect.same(Right((Left(StoreError.VersionConflict(1L, 2L)), Some(10), undecodable)), result))
    }
  }

  test("an undisturbed read of a past version takes its records once and succeeds") {
    attempt { implicit h =>
      for {
        s    <- stores
        _    <- s._3.commit(v(1L), Batch.put(1, 20))
        at0  <- s._2.getAt(1, v(0L))
        at1  <- s._2.getAt(1, v(1L))
        at2  <- s._2.getAt(1, v(2L))
        none <- s._2.getAt(7, v(2L))
      } yield (at0, at1, at2, none)
    }.map(result => expect.same(Right((None, Some(10), Some(20), None)), result))
  }
}
