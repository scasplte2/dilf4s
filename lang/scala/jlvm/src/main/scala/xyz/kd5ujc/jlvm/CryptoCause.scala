package xyz.kd5ujc.jlvm

import xyz.kd5ujc.core.canonical.WireProjection
import xyz.kd5ujc.models.{jlvm_errors => views}

/** The refusal of the cryptographic family a Crypto error wraps, retained whole (jlvm.md section 3). */
enum CryptoCause {
  case Signing(error: xyz.kd5ujc.crypto.signing.CryptoError)
  case Sigma(error: xyz.kd5ujc.crypto.sigma.SigmaError)
  case Zk(error: xyz.kd5ujc.crypto.zk.ZkError)
  case Groth16(error: xyz.kd5ujc.crypto.zk.Groth16Error)
  case Vrf(error: xyz.kd5ujc.crypto.vrf.VrfError)
  case Hash(error: xyz.kd5ujc.core.hash.HashError)
  case Merkle(error: xyz.kd5ujc.accumulators.merkle.MerkleError)
  case Trie(error: xyz.kd5ujc.accumulators.trie.TrieError)
  case Poseidon(error: xyz.kd5ujc.core.hash.PoseidonError)
  case PoseidonMerkle(error: xyz.kd5ujc.accumulators.poseidon.PoseidonMerkleError)

  def kind: CryptoCauseKind = this match {
    case Signing(_)        => CryptoCauseKind.Signing
    case Sigma(_)          => CryptoCauseKind.Sigma
    case Zk(_)             => CryptoCauseKind.Zk
    case Groth16(_)        => CryptoCauseKind.Groth16
    case Vrf(_)            => CryptoCauseKind.Vrf
    case Hash(_)           => CryptoCauseKind.Hash
    case Merkle(_)         => CryptoCauseKind.Merkle
    case Trie(_)           => CryptoCauseKind.Trie
    case Poseidon(_)       => CryptoCauseKind.Poseidon
    case PoseidonMerkle(_) => CryptoCauseKind.PoseidonMerkle
  }

  def message: String = this match {
    case Signing(e)        => e.message
    case Sigma(e)          => e.message
    case Zk(e)             => e.message
    case Groth16(e)        => e.message
    case Vrf(e)            => e.message
    case Hash(e)           => e.toString
    case Merkle(e)         => e.message
    case Trie(e)           => e.message
    case Poseidon(e)       => e.toString
    case PoseidonMerkle(e) => e.message
  }
}

object CryptoCause {

  /**
   * Each family's refusal as its own wire view (`jlvm-crypto-cause`): the hash and Poseidon families' errors are their
   * views already.
   */
  given WireProjection[CryptoCause, views.JlvmCryptoCause] = {
    case Signing(e) =>
      views.JlvmCryptoCause.Signing(
        WireProjection[xyz.kd5ujc.crypto.signing.CryptoError, xyz.kd5ujc.models.crypto_errors.CryptoError].wire(e)
      )
    case Sigma(e) =>
      views.JlvmCryptoCause.Sigma(WireProjection[xyz.kd5ujc.crypto.sigma.SigmaError, xyz.kd5ujc.models.crypto_errors.SigmaError].wire(e))
    case Zk(e) => views.JlvmCryptoCause.Zk(WireProjection[xyz.kd5ujc.crypto.zk.ZkError, xyz.kd5ujc.models.crypto_errors.ZkError].wire(e))
    case Groth16(e) =>
      views.JlvmCryptoCause.Groth16(WireProjection[xyz.kd5ujc.crypto.zk.Groth16Error, xyz.kd5ujc.models.crypto_errors.Groth16Error].wire(e))
    case Vrf(e) =>
      views.JlvmCryptoCause.Vrf(WireProjection[xyz.kd5ujc.crypto.vrf.VrfError, xyz.kd5ujc.models.crypto_errors.VrfError].wire(e))
    case Hash(e) => views.JlvmCryptoCause.Hash(e)
    case Merkle(e) =>
      views.JlvmCryptoCause.Merkle(
        WireProjection[xyz.kd5ujc.accumulators.merkle.MerkleError, xyz.kd5ujc.models.proofs_errors.MerkleError].wire(e)
      )
    case Trie(e) =>
      views.JlvmCryptoCause.Trie(WireProjection[xyz.kd5ujc.accumulators.trie.TrieError, xyz.kd5ujc.models.proofs_errors.TrieError].wire(e))
    case Poseidon(e) => views.JlvmCryptoCause.Poseidon(e)
    case PoseidonMerkle(e) =>
      views.JlvmCryptoCause.PoseidonMerkle(
        WireProjection[xyz.kd5ujc.accumulators.poseidon.PoseidonMerkleError, xyz.kd5ujc.models.proofs_errors.PoseidonMerkleError].wire(e)
      )
  }
}
