package xyz.kd5ujc.dilf4s.internal

import xyz.kd5ujc.accumulators.versioned.{VersionedTrieError, VtRootComponent}
import xyz.kd5ujc.core.canonical.Preview
import xyz.kd5ujc.dilf4s.error.{Preview => JPreview, RootComponent, StoreError => JStoreError, VersionedTrieError => JVersionedTrieError}
import xyz.kd5ujc.storage.{
  BackendOperation,
  ConfigReason,
  CorruptionReason,
  EncodingReason,
  StoreContext,
  StoreError,
  StoreErrorKind,
  StoredRecord
}

import scodec.bits.ByteVector
import weaver.SimpleIOSuite

object StoreErrorAdapterSuite extends SimpleIOSuite {

  private val failure = new RuntimeException("native failure")

  pureTest("all seven store cases preserve their Java fields and render only at the boundary") {
    val cases: Vector[(StoreError, JStoreError)] = Vector(
      StoreError.Encoding(StoreContext.Key, EncodingReason.FixedWidth(8, 7)) -> new JStoreError.Encoding("key", "expected 8 bytes, got 7"),
      StoreError.NotFound(99, Preview.of("ab"))                              -> new JStoreError.NotFound(99, new JPreview("ab", 2, false)),
      StoreError.VersionConflict(2, 3)                                       -> new JStoreError.VersionConflict(2, 3),
      StoreError.UnknownVersion(4, 3)                                        -> new JStoreError.UnknownVersion(4, 3),
      StoreError.Pruned(2, 3)                                                -> new JStoreError.Pruned(2, 3),
      StoreError.Backend(BackendOperation.Get, failure) -> new JStoreError.Backend(JStoreError.BackendOperation.Call.GET, failure),
      StoreError.Corrupt(CorruptionReason.Width(StoredRecord.Version, 1, 8)) -> new JStoreError.Corrupt("version record has 1 bytes")
    )
    expect
      .same(7, cases.size)
      .and(expect.same(StoreErrorKind.values.toVector, cases.map(_._1.kind)))
      .and(expect.same(cases.map(_._2), cases.map(c => Errors.storeError(c._1))))
      .and(expect.same(JStoreError.Kind.values.toVector, cases.map(_._2.kind)))
  }

  pureTest("a backend failure keeps the backend's exception as its cause and renders it only in message()") {
    val bare = new RuntimeException()
    val path = java.nio.file.Paths.get("/tmp/store")
    val operations: Vector[(BackendOperation, JStoreError.BackendOperation)] = Vector(
      BackendOperation.LoadLibrary -> JStoreError.BackendOperation.Call.LOAD_LIBRARY,
      BackendOperation.Compact     -> JStoreError.BackendOperation.Call.COMPACT,
      BackendOperation.Get         -> JStoreError.BackendOperation.Call.GET,
      BackendOperation.MultiGet    -> JStoreError.BackendOperation.Call.MULTI_GET,
      BackendOperation.BatchPut    -> JStoreError.BackendOperation.Call.BATCH_PUT,
      BackendOperation.BatchDelete -> JStoreError.BackendOperation.Call.BATCH_DELETE,
      BackendOperation.Write       -> JStoreError.BackendOperation.Call.WRITE,
      BackendOperation.Seek        -> JStoreError.BackendOperation.Call.SEEK,
      BackendOperation.Iterate     -> JStoreError.BackendOperation.Call.ITERATE,
      BackendOperation.Status      -> JStoreError.BackendOperation.Call.STATUS,
      BackendOperation.Open(path)  -> new JStoreError.BackendOperation.Open(path)
    )
    val mapped = operations.map(o => Errors.storeError(StoreError.Backend(o._1, failure)))
    val bareBackend = Errors.storeError(StoreError.Backend(BackendOperation.Get, bare))
    expect
      .same(operations.map(o => new JStoreError.Backend(o._2, failure)), mapped)
      .and(expect.same(operations.map(_._1.label), operations.map(_._2.label)))
      .and(expect(mapped.forall { case b: JStoreError.Backend => b.cause eq failure; case _ => false }, "the cause is the same exception"))
      .and(expect.same(new JStoreError.Backend(JStoreError.BackendOperation.Call.GET, bare), bareBackend))
      .and(expect.same(Some("get: native failure"), mapped.lift(2).collect { case b: JStoreError.Backend => b.message }))
      .and(expect.same(Some("get: java.lang.RuntimeException"), Some(bareBackend).collect { case b: JStoreError.Backend => b.message }))
  }

  pureTest("a refused backend setting is InvalidConfig, a Backend kind with the setting and both bounds typed in Java") {
    val cases: Vector[(StoreError, JStoreError)] = Vector(
      StoreError.InvalidConfig(ConfigReason.ScanChunkSize(0, 1)) ->
      new JStoreError.InvalidConfig(new JStoreError.ConfigReason.ScanChunkSize(0, 1)),
      StoreError.InvalidConfig(ConfigReason.BlockCacheBytes(-1L, 0L)) ->
      new JStoreError.InvalidConfig(new JStoreError.ConfigReason.BlockCacheBytes(-1L, 0L))
    )
    expect
      .same(Vector(StoreErrorKind.Backend, StoreErrorKind.Backend), cases.map(_._1.kind))
      .and(expect.same(cases.map(_._2), cases.map(c => Errors.storeError(c._1))))
      .and(expect.same(Vector(JStoreError.Kind.BACKEND, JStoreError.Kind.BACKEND), cases.map(_._2.kind)))
      .and(
        expect.same(
          Vector("configure scanChunkSize: 0 is below the minimum 1", "configure blockCacheBytes: -1 is below the minimum 0"),
          cases.collect { case (_, c: JStoreError.InvalidConfig) => c.message }
        )
      )
  }

  pureTest("an absent parent root remains optional until Java rendering") {
    val error = VersionedTrieError.RootMismatch(VtRootComponent.Parent, None, Some(ByteVector(0xab)))
    expect.same(new JVersionedTrieError.RootMismatch(RootComponent.PARENT, "none", "ab"), Errors.versionedTrieError(error))
  }
}
