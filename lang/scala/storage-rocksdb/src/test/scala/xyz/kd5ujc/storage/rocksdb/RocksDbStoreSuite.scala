package xyz.kd5ujc.storage.rocksdb

import java.nio.file.{Files, Path}
import java.util.Comparator

import cats.effect.{IO, Resource}
import cats.mtl.Raise
import cats.syntax.all._

import xyz.kd5ujc.storage.{BackendOperation, ConfigReason, RawStore, StoreBehaviours, StoreError}

import weaver.SimpleIOSuite
import weaver.scalacheck.Checkers

object RocksDbStoreSuite extends SimpleIOSuite with Checkers with StoreBehaviours {

  def backend: String = "rocksdb"

  private val tempDir: Resource[IO, Path] =
    Resource.make(IO.blocking(Files.createTempDirectory("dilf4s-rocksdb-")))(dir =>
      IO.blocking(Files.walk(dir).sorted(Comparator.reverseOrder[Path]()).forEach(p => Files.delete(p)))
    )

  def withRaw[A](use: RawStore[IO] => IO[A])(implicit R: Raise[IO, StoreError]): IO[A] =
    tempDir.flatMap(dir => RocksDbStore.open[IO](dir.resolve("db"), RocksDbConfig(syncWrites = false, scanChunkSize = 7))).use(use)

  test("data survives closing and reopening the database") {
    expectOk { implicit r =>
      tempDir.use { dir =>
        val path = dir.resolve("db")
        RocksDbStore.open[IO](path).use(_.write(xyz.kd5ujc.storage.RawBatch.put(scodec.bits.ByteVector(1), scodec.bits.ByteVector(2)))) >>
        RocksDbStore.open[IO](path).use(_.get(scodec.bits.ByteVector(1))).map(v => expect.same(Some(scodec.bits.ByteVector(2)), v))
      }
    }
  }

  test("compaction after deleting a range keeps the remaining data intact") {
    expectOk { implicit r =>
      tempDir.use { dir =>
        RocksDbStore.open[IO](dir.resolve("db")).use { db =>
          val keys = (0 until 2000).toList.map(i => scodec.bits.ByteVector.fromInt(i))
          db.write(keys.foldLeft(xyz.kd5ujc.storage.RawBatch.empty)((b, k) => b ++ xyz.kd5ujc.storage.RawBatch.put(k, k))) >>
          db.write(keys.take(1500).foldLeft(xyz.kd5ujc.storage.RawBatch.empty)((b, k) => b ++ xyz.kd5ujc.storage.RawBatch.delete(k))) >>
          db.compact(xyz.kd5ujc.storage.ByteRange.all) >>
          db.compact(xyz.kd5ujc.storage.ByteRange(None, Some(scodec.bits.ByteVector.fromInt(1700)))) >>
          db.scan(xyz.kd5ujc.storage.ByteRange.all).compile.toList.map(rest => expect.same(keys.drop(1500).map(k => k -> k), rest))
        }
      }
    }
  }

  test("a second open of a locked database is a typed backend error") {
    attempt { implicit r =>
      tempDir.use { dir =>
        val path = dir.resolve("db")
        RocksDbStore.open[IO](path).use(_ => RocksDbStore.open[IO](path).use(_ => IO.unit))
      }
    }.map {
      case Left(StoreError.Backend(_, _)) => success
      case other                          => failure(s"expected a backend error, got $other")
    }
  }

  test("native failures retain the exact operation and original RocksDB exception") {
    val cause = new org.rocksdb.RocksDBException("injected native failure")
    attempt { implicit r =>
      RocksDbStore.native[IO, Unit](BackendOperation.Get)(throw cause)
    }.map(result => expect.same(Left(StoreError.Backend(BackendOperation.Get, cause)), result))
  }

  test("non-RocksDB failures remain in the effect error channel") {
    val cause = new IllegalStateException("injected non-native failure")
    attempt { implicit r =>
      RocksDbStore.native[IO, Unit](BackendOperation.Get)(throw cause)
    }.attempt.map(result => expect.same(Left(cause), result))
  }

  test("a scan chunk size below 1 is refused at open with the value given, before the database is created") {
    List(0, -1, Int.MinValue).traverse { size =>
      tempDir.use { dir =>
        val path = dir.resolve("db")
        attempt(implicit r => RocksDbStore.open[IO](path, RocksDbConfig(scanChunkSize = size)).use(_ => IO.unit))
          .flatMap(result => IO.blocking(Files.exists(path)).map(created => (result, created)))
      }.map(outcome => expect.same((Left(StoreError.InvalidConfig(ConfigReason.ScanChunkSize(size, 1))), false), outcome))
    }.map(_.combineAll)
  }

  test("a negative block cache size is refused at open with the value given, before the database is created") {
    List(-1L, Long.MinValue).traverse { bytes =>
      tempDir.use { dir =>
        val path = dir.resolve("db")
        attempt(implicit r => RocksDbStore.open[IO](path, RocksDbConfig(blockCacheBytes = bytes)).use(_ => IO.unit))
          .flatMap(result => IO.blocking(Files.exists(path)).map(created => (result, created)))
      }.map(outcome => expect.same((Left(StoreError.InvalidConfig(ConfigReason.BlockCacheBytes(bytes, 0L))), false), outcome))
    }.map(_.combineAll)
  }

  test("the scan chunk size is refused before the block cache size, and the least of each opens") {
    val both = RocksDbConfig(scanChunkSize = 0, blockCacheBytes = -1L)
    val least = RocksDbConfig(syncWrites = false, scanChunkSize = 1, blockCacheBytes = 0L)
    val keys = (0 until 5).toList.map(i => scodec.bits.ByteVector.fromInt(i))
    attempt { implicit r =>
      tempDir.flatMap(dir => RocksDbStore.open[IO](dir.resolve("db"), least)).use { db =>
        db.write(keys.foldLeft(xyz.kd5ujc.storage.RawBatch.empty)((b, k) => b ++ xyz.kd5ujc.storage.RawBatch.put(k, k))) >>
        db.scan(xyz.kd5ujc.storage.ByteRange.all).compile.toList
      }
    }.map { scanned =>
      expect
        .same(Left(StoreError.InvalidConfig(ConfigReason.ScanChunkSize(0, 1))), both.validated)
        .and(expect.same(Right(least), least.validated))
        .and(expect.same(Right(keys.map(k => k -> k)), scanned))
    }
  }
}
