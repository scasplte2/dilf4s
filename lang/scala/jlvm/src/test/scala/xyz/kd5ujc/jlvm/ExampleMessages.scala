package xyz.kd5ujc.jlvm

import java.nio.charset.StandardCharsets.UTF_8

import xyz.kd5ujc.core.hash.{Blake2b256, Hasher}

import scodec.bits.ByteVector

/**
 * What the example contracts' signers sign. Each message starts with the hash of a domain tag naming the contract and
 * the record, and every field after it has a fixed width (a variable-length field enters as its hash), so no two
 * distinct records share a message.
 */
object ExampleMessages {

  private def be(i: BigInt, n: Int): ByteVector = ByteVector(i.toByteArray).takeRight(n.toLong).padLeft(n.toLong)

  /**
   * `multisig_wallet`'s `execute`: the EIP-191 `personal_sign` digest of Keccak-256 over the tag's hash, the wallet's
   * hash, the nonce (32 bytes), the 20-byte destination, the value (32 bytes) and the call data's hash.
   */
  def multisigExecute(wallet: ByteVector, nonce: BigInt, to: ByteVector, value: BigInt, data: ByteVector): ByteVector =
    EthKeys.personal(
      EthKeys.keccak(
        EthKeys.keccak("dilf4s/example/multisig_wallet/execute/v1") ++ EthKeys.keccak(wallet) ++ be(nonce, 32) ++ to ++
        be(value, 32) ++ EthKeys.keccak(data)
      )
    )

  private def blake2b(b: ByteVector): ByteVector = Hasher[Blake2b256].digest(b).bytes

  /**
   * `oracle_pool`'s datapoint for `epoch` (the epoch it updates to): BLAKE2b-256 over the round's hash (of the tag's
   * hash, the pool's hash and the epoch, 8 bytes) and the value (32 bytes).
   */
  def oracleDatapoint(pool: ByteVector, epoch: BigInt, value: BigInt): ByteVector =
    blake2b(
      blake2b(blake2b(ByteVector("dilf4s/example/oracle_pool/datapoint/v1".getBytes(UTF_8))) ++ blake2b(pool) ++ be(epoch, 8)) ++
      be(value, 32)
    )
}
