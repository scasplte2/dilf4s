package xyz.kd5ujc.dilf4s.internal

import xyz.kd5ujc.dilf4s.error.{
  CanonicalError => JCanonical,
  CryptoCause => JCause,
  CryptoError => JCrypto,
  EncodeError => JEncode,
  Groth16Error => JGroth16,
  HashError => JHash,
  HostType => JHostType,
  JlvmError => JJlvm,
  KesError => JKes,
  KeyError => JKey,
  LoadError => JLoad,
  MerkleError => JMerkle,
  NumberBound => JNumberBound,
  PoseidonError => JPoseidon,
  PoseidonMerkleError => JPoseidonMerkle,
  RenderError => JRender,
  SigmaError => JSigma,
  StateKeyError => JStateKey,
  StoreError => JStore,
  TrieError => JTrie,
  UnsupportedItem => JUnsupported,
  VersionedTrieError => JVersionedTrie,
  VrfError => JVrf,
  ZkError => JZk
}
import xyz.kd5ujc.models.codec_errors.{CanonicalErrorKind, HostType, NumberBoundKind, StateKeyErrorKind, UnsupportedItemKind}
import xyz.kd5ujc.models.crypto_errors.{
  CryptoErrorKind,
  Groth16ErrorKind,
  KesErrorKind,
  KeyErrorKind,
  SigmaErrorKind,
  VrfErrorKind,
  ZkErrorKind
}
import xyz.kd5ujc.models.hash_errors.HashErrorKind
import xyz.kd5ujc.models.jlvm_errors.{JlvmCryptoCauseKind, JlvmErrorKind}
import xyz.kd5ujc.models.proofs_errors.{MerkleErrorKind, PoseidonErrorKind, PoseidonMerkleErrorKind, TrieErrorKind, VersionedTrieErrorKind}
import xyz.kd5ujc.models.store_errors.StoreErrorKind

import weaver.FunSuite

/**
 * Each Java family's closed `Kind` is its schema's kinds, by wire name and in the schema's order, and a family the
 * schema gives no `TypeMismatch` adds one, last, for a null argument. The binding's own families (`EncodeError`,
 * `RenderError`, `LoadError`) name theirs here.
 */
object KindSuite extends FunSuite {

  private val typeMismatch = Vector("TypeMismatch")

  test("the codec families' kinds are the schema's, and CanonicalError's TypeMismatch is the schema's own") {
    expect
      .same(CanonicalErrorKind.values.toVector.map(_.wire), JCanonical.Kind.values.toVector.map(_.wire))
      .and(expect.same(StateKeyErrorKind.values.toVector.map(_.wire) ++ typeMismatch, JStateKey.Kind.values.toVector.map(_.wire)))
      .and(expect.same(NumberBoundKind.values.toVector.map(_.wire), JNumberBound.Kind.values.toVector.map(_.wire)))
      .and(expect.same(UnsupportedItemKind.values.toVector.map(_.wire), JUnsupported.Kind.values.toVector.map(_.wire)))
      .and(expect.same(HashErrorKind.values.toVector.map(_.wire) ++ typeMismatch, JHash.Kind.values.toVector.map(_.wire)))
  }

  test("the crypto families' kinds are the schema's, then KES's leaf refusal as crypto-error's InvalidKey, then TypeMismatch") {
    expect
      .same(CryptoErrorKind.values.toVector.map(_.wire) ++ typeMismatch, JCrypto.Kind.values.toVector.map(_.wire))
      .and(expect.same(KeyErrorKind.values.toVector.map(_.wire) ++ typeMismatch, JKey.Kind.values.toVector.map(_.wire)))
      .and(expect.same(VrfErrorKind.values.toVector.map(_.wire) ++ typeMismatch, JVrf.Kind.values.toVector.map(_.wire)))
      .and(
        expect.same(
          KesErrorKind.values.toVector.map(_.wire) ++ Vector(CryptoErrorKind.InvalidKey.wire) ++ typeMismatch,
          JKes.Kind.values.toVector.map(_.wire)
        )
      )
      .and(expect.same(SigmaErrorKind.values.toVector.map(_.wire) ++ typeMismatch, JSigma.Kind.values.toVector.map(_.wire)))
      .and(expect.same(ZkErrorKind.values.toVector.map(_.wire) ++ typeMismatch, JZk.Kind.values.toVector.map(_.wire)))
      .and(expect.same(Groth16ErrorKind.values.toVector.map(_.wire) ++ typeMismatch, JGroth16.Kind.values.toVector.map(_.wire)))
  }

  test("the proof, store and JLVM families' kinds are the schema's, then TypeMismatch where a call takes arguments") {
    expect
      .same(MerkleErrorKind.values.toVector.map(_.wire) ++ typeMismatch, JMerkle.Kind.values.toVector.map(_.wire))
      .and(expect.same(PoseidonErrorKind.values.toVector.map(_.wire) ++ typeMismatch, JPoseidon.Kind.values.toVector.map(_.wire)))
      .and(
        expect.same(PoseidonMerkleErrorKind.values.toVector.map(_.wire) ++ typeMismatch, JPoseidonMerkle.Kind.values.toVector.map(_.wire))
      )
      .and(expect.same(TrieErrorKind.values.toVector.map(_.wire) ++ typeMismatch, JTrie.Kind.values.toVector.map(_.wire)))
      .and(
        expect.same(VersionedTrieErrorKind.values.toVector.map(_.wire) ++ typeMismatch, JVersionedTrie.Kind.values.toVector.map(_.wire))
      )
      .and(expect.same(StoreErrorKind.values.toVector.map(_.wire), JStore.Kind.values.toVector.map(_.wire)))
      .and(
        // a refused backend setting is its own kind, last
        expect.same(
          Vector("Encoding", "NotFound", "VersionConflict", "UnknownVersion", "Pruned", "Backend", "Corrupt", "InvalidConfig"),
          JStore.Kind.values.toVector.map(_.wire)
        )
      )
      .and(expect.same(JlvmErrorKind.values.toVector.map(_.wire) ++ typeMismatch, JJlvm.Kind.values.toVector.map(_.wire)))
      .and(expect.same(JlvmCryptoCauseKind.values.toVector.map(_.wire), JCause.Kind.values.toVector.map(_.wire)))
  }

  test("the host types a null argument's ArgumentType names are the schema's host-type, by wire name and in its order") {
    expect.same(HostType.values.toVector.map(_.wire), JHostType.values.toVector.map(_.wire))
  }

  test("the binding's own families name their kinds") {
    expect
      .same(Vector(JEncode.Kind.TOO_LARGE, JEncode.Kind.TYPE_MISMATCH), JEncode.Kind.values.toVector)
      .and(expect.same(Vector("TooLarge", "TypeMismatch"), JEncode.Kind.values.toVector.map(_.wire)))
      .and(expect.same(Vector(JRender.Kind.CANONICAL, JRender.Kind.TOO_LARGE), JRender.Kind.values.toVector))
      .and(expect.same(Vector("Canonical", "TooLarge"), JRender.Kind.values.toVector.map(_.wire)))
      .and(expect.same(Vector(JLoad.Kind.FAILED, JLoad.Kind.UNLINKED), JLoad.Kind.values.toVector))
      .and(expect.same(Vector("Failed", "Unlinked"), JLoad.Kind.values.toVector.map(_.wire)))
  }
}
