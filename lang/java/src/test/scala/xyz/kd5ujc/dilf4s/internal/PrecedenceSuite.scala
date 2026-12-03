package xyz.kd5ujc.dilf4s.internal

import java.util.OptionalLong

import xyz.kd5ujc.accumulators.merkle.MerkleError
import xyz.kd5ujc.accumulators.versioned.{DigestSubject, MalformedReason, VersionedTrieError}
import xyz.kd5ujc.core.hash.{HashAlgorithm, HashError}
import xyz.kd5ujc.crypto.keys.{Bip39, KeyError}
import xyz.kd5ujc.dilf4s.error.{KeyError => JKey, MerkleError => JMerkle, VersionedTrieError => JVersioned}
import xyz.kd5ujc.dilf4s.{Bip39 => JBip39, Hashing, Merkle, Result, Value, VersionedTrie}

import weaver.FunSuite

/**
 * Two faults in one call, one a null element: the call's fixed-cost check (a width, a count) wins, before an element is
 * read, and its refusal is exactly the reference's, built here from the reference's own case and payload.
 */
object PrecedenceSuite extends FunSuite {

  private val sha256 = Hashing.Algorithm.SHA_256
  private val digest = new Array[Byte](32)
  private val short = new Array[Byte](1)
  private val tooShort = HashError.InvalidLength(HashAlgorithm.Sha256, 32L, 1L)

  private def withANull[A](present: A*): java.util.List[A] = {
    val l = new java.util.ArrayList[A]()
    present.foreach(l.add)
    l.add(null.asInstanceOf[A])
    l
  }

  test("a Merkle verifier's root widths before its path") {
    val path = withANull[Array[Byte]]()
    expect
      .same(
        new Result.Err[java.lang.Boolean, JMerkle](
          Errors.merkleError(MerkleError.Encoding(MerkleError.EncodingReason.InvalidDigest(MerkleError.DigestSubject.Root, tooShort)))
        ): Result[java.lang.Boolean, JMerkle],
        Merkle.verifyInclusion(Merkle.Profile.DILF4S, sha256, short, digest, new Merkle.InclusionProof(0, 1, path))
      )
      .and(
        expect.same(
          new Result.Err[java.lang.Boolean, JMerkle](
            Errors.merkleError(MerkleError.Encoding(MerkleError.EncodingReason.InvalidDigest(MerkleError.DigestSubject.LeafHash, tooShort)))
          ): Result[java.lang.Boolean, JMerkle],
          Merkle.verifyInclusion(Merkle.Profile.DILF4S, sha256, digest, short, new Merkle.InclusionProof(0, 1, path))
        )
      )
      .and(
        expect.same(
          new Result.Err[java.lang.Boolean, JMerkle](
            Errors.merkleError(MerkleError.Encoding(MerkleError.EncodingReason.InvalidDigest(MerkleError.DigestSubject.NewRoot, tooShort)))
          ): Result[java.lang.Boolean, JMerkle],
          Merkle.verifyConsistency(Merkle.Profile.DILF4S, sha256, digest, short, new Merkle.ConsistencyProof(1, 2, path))
        )
      )
  }

  test("a versioned verifier's root width before its claims") {
    val claims = new java.util.ArrayList[java.util.Map.Entry[java.lang.Long, Array[Byte]]]()
    claims.add(new java.util.AbstractMap.SimpleEntry[java.lang.Long, Array[Byte]](0L, null))
    expect.same(
      new Result.Err[java.lang.Boolean, JVersioned](
        Errors.versionedTrieError(VersionedTrieError.Malformed(MalformedReason.Digest(tooShort, DigestSubject.Root)))
      ): Result[java.lang.Boolean, JVersioned],
      VersionedTrie.verifyVersions(8, sha256, short, Value.nul(), 0L, OptionalLong.empty(), claims)
    )
  }

  test("a word list's count before its words") {
    expect.same(
      new Result.Err[JBip39.WordList, JKey](
        Errors.keyError(KeyError.InvalidWordList(Bip39.Language.English, KeyError.WordListReason.Count(2)))
      ): Result[JBip39.WordList, JKey],
      JBip39.wordList(JBip39.Language.ENGLISH, withANull("a"))
    )
  }
}
