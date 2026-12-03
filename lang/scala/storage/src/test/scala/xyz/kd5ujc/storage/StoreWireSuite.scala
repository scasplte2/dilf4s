package xyz.kd5ujc.storage

import java.nio.file.Paths

import xyz.kd5ujc.core.canonical.WireProjection
import xyz.kd5ujc.models.{store_errors => wire}
import xyz.kd5ujc.storage.StoreWire.given

import weaver.FunSuite

/**
 * The store's typed reasons project onto their generated wire views (store-errors.cddl), case by case: an open's path
 * stays native, and a configuration refusal is its own kind.
 */
object StoreWireSuite extends FunSuite {

  private def project[N, W](n: N)(using p: WireProjection[N, W]): W = p.wire(n)

  test("a store's contexts, operations, records and settings project case by case") {
    val contexts: List[(StoreContext, wire.StoreContext)] = List(
      StoreContext.Key            -> wire.StoreContext.Key,
      StoreContext.Value          -> wire.StoreContext.Value,
      StoreContext.Namespace      -> wire.StoreContext.Namespace,
      StoreContext.StateKey       -> wire.StoreContext.StateKey,
      StoreContext.VersionRecord  -> wire.StoreContext.VersionRecord,
      StoreContext.TrieNode       -> wire.StoreContext.TrieNode,
      StoreContext.MerkleLogState -> wire.StoreContext.MerkleLogState
    )
    val operations: List[(BackendOperation, wire.StoreBackendOperation)] = List(
      BackendOperation.LoadLibrary             -> wire.StoreBackendOperation.LoadLibrary,
      BackendOperation.Open(Paths.get("/tmp")) -> wire.StoreBackendOperation.Open,
      BackendOperation.Compact                 -> wire.StoreBackendOperation.Compact,
      BackendOperation.Get                     -> wire.StoreBackendOperation.Get,
      BackendOperation.MultiGet                -> wire.StoreBackendOperation.MultiGet,
      BackendOperation.BatchPut                -> wire.StoreBackendOperation.BatchPut,
      BackendOperation.BatchDelete             -> wire.StoreBackendOperation.BatchDelete,
      BackendOperation.Write                   -> wire.StoreBackendOperation.Write,
      BackendOperation.Seek                    -> wire.StoreBackendOperation.Seek,
      BackendOperation.Iterate                 -> wire.StoreBackendOperation.Iterate,
      BackendOperation.Status                  -> wire.StoreBackendOperation.Status
    )
    val records: List[(StoredRecord, wire.StoreRecord)] = List(
      StoredRecord.Version      -> wire.StoreRecord.Version,
      StoredRecord.TrieState    -> wire.StoreRecord.TrieState,
      StoredRecord.VersionIndex -> wire.StoreRecord.VersionIndex
    )
    val settings: List[(ConfigReason, wire.StoreConfigReason)] = List(
      ConfigReason.ScanChunkSize(0, 1)      -> wire.StoreConfigReason.ScanChunkSize(0, 1),
      ConfigReason.BlockCacheBytes(-1L, 0L) -> wire.StoreConfigReason.BlockCacheBytes(-1L, 0L)
    )
    expect
      .same(StoreContext.values.length, contexts.size)
      .and(expect.same(contexts.map(_._2), contexts.map(c => project[StoreContext, wire.StoreContext](c._1))))
      .and(
        expect
          .same(wire.StoreBackendOperation.values.toList, operations.map(o => project[BackendOperation, wire.StoreBackendOperation](o._1)))
      )
      .and(expect.same(StoredRecord.values.length, records.size))
      .and(expect.same(records.map(_._2), records.map(r => project[StoredRecord, wire.StoreRecord](r._1))))
      .and(expect.same(settings.map(_._2), settings.map(s => project[ConfigReason, wire.StoreConfigReason](s._1))))
      .and(
        expect.same(
          settings.map(s => Right(s._2)),
          settings.map(s => wire.StoreConfigReason.codec.encode(s._2).flatMap(wire.StoreConfigReason.codec.decoder.decode))
        )
      )
  }

  test("a configuration refusal is its own kind, not a backend's") {
    expect.same(StoreErrorKind.InvalidConfig, StoreError.InvalidConfig(ConfigReason.ScanChunkSize(0, 1)).kind)
  }
}
