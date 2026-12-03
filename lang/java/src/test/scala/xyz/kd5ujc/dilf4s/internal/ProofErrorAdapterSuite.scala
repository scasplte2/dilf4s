package xyz.kd5ujc.dilf4s.internal

import java.math.BigInteger

import scala.jdk.CollectionConverters._

import xyz.kd5ujc.accumulators.merkle.{MerkleError, MerkleErrorKind}
import xyz.kd5ujc.accumulators.poseidon.{PoseidonMerkleError, PoseidonMerkleErrorKind}
import xyz.kd5ujc.accumulators.trie.{KeyMode, TrieError, TrieErrorKind}
import xyz.kd5ujc.core.canonical.{DecodeFailure, DecodeReason, Preview}
import xyz.kd5ujc.core.hash.{Fr, HashError, PoseidonError}
import xyz.kd5ujc.dilf4s.Hashing.Algorithm
import xyz.kd5ujc.dilf4s.error.{MerkleError => JMerkle, PoseidonMerkleError => JPoseidonMerkle, TrieError => JTrie}
import xyz.kd5ujc.dilf4s.{Merkle, Poseidon, Result, Value}

import scodec.bits.ByteVector
import weaver.SimpleIOSuite

/** The Java records render the native proof errors' typed reasons only at this boundary, kind for kind. */
object ProofErrorAdapterSuite extends SimpleIOSuite {
  private val short = HashError.InvalidLength(xyz.kd5ujc.core.hash.HashAlgorithm.Sha256, 32L, 31L)
  private val missing = DecodeFailure(Nil, DecodeReason.MissingKey(Preview.of("index")))

  pureTest("every Merkle case maps to its Java record, roots as hex") {
    val cases: Vector[(MerkleError, JMerkle)] = Vector(
      MerkleError.IndexOutOfRange(9, 8) -> new JMerkle.IndexOutOfRange(BigInteger.valueOf(9), BigInteger.valueOf(8)),
      MerkleError.InvalidSizes(3, 2)    -> new JMerkle.InvalidSizes(BigInteger.valueOf(3), BigInteger.valueOf(2)),
      MerkleError.InvalidProof(MerkleError.ProofReason.PathTooShort(MerkleError.ProofForm.Inclusion)) ->
      new JMerkle.InvalidProof("path is too short for the tree size"),
      MerkleError.RootMismatch(ByteVector(0x01), ByteVector(0xab)) -> new JMerkle.RootMismatch("01", "ab"),
      MerkleError.Encoding(MerkleError.EncodingReason.InvalidDigest(MerkleError.DigestSubject.OldRoot, short)) ->
      new JMerkle.Encoding("old root: InvalidLength(SHA-256,32,31)"),
      MerkleError.TooLarge(16777216L) -> new JMerkle.TooLarge(16777216L)
    )
    expect
      .same(MerkleErrorKind.values.toVector, cases.map(_._1.kind))
      .and(expect.same(cases.map(_._2), cases.map(c => Errors.merkleError(c._1))))
      .and(expect.same(JMerkle.Kind.values.toVector.filterNot(_ == JMerkle.Kind.TYPE_MISMATCH), cases.map(_._2.kind)))
  }

  pureTest("every trie case maps to its Java record, digests as hex and queries by their label") {
    val fixed2 = KeyMode.fixed(2).toOption.get
    val cases: Vector[(TrieError, JTrie)] = Vector(
      TrieError.InvalidKey(TrieError.KeyReason.FixedLength(2, 3L)) -> new JTrie.InvalidKey("fixed(2) mode needs 2-byte keys, got 3"),
      TrieError.MissingNode(ByteVector(0xab, 0xcd))                -> new JTrie.MissingNode("abcd"),
      TrieError.InvalidNode(TrieError.NodeReason.BranchChildren) -> new JTrie.InvalidNode(
        "a branch needs two children, or one child and a value"
      ),
      TrieError.InvalidProof(TrieError.ProofReason.LeafEnd(8L, fixed2)) -> new JTrie.InvalidProof(
        s"leaf ends at bit 8, invalid for $fixed2"
      ),
      TrieError.RootMismatch(ByteVector(0x01), ByteVector(0x02))   -> new JTrie.RootMismatch("01", "02"),
      TrieError.Encoding(TrieError.EncodingReason.Decode(missing)) -> new JTrie.Encoding(missing.message),
      TrieError.NotCovered(TrieError.Query.Prefix)                 -> new JTrie.NotCovered("the prefix"),
      TrieError.TooLarge(16777216L)                                -> new JTrie.TooLarge(16777216L)
    )
    expect
      .same(TrieErrorKind.values.toVector, cases.map(_._1.kind))
      .and(expect.same(cases.map(_._2), cases.map(c => Errors.trieError(c._1))))
      .and(expect.same(JTrie.Kind.values.toVector.filterNot(_ == JTrie.Kind.TYPE_MISMATCH), cases.map(_._2.kind)))
  }

  pureTest("every Poseidon Merkle case maps to its Java record") {
    val cases: Vector[(PoseidonMerkleError, JPoseidonMerkle)] = Vector(
      PoseidonMerkleError.Position(9L, 8L)     -> new JPoseidonMerkle.Position(9L, 8L),
      PoseidonMerkleError.Depth(0L)            -> new JPoseidonMerkle.Depth(0L),
      PoseidonMerkleError.OccupiedPosition(3L) -> new JPoseidonMerkle.OccupiedPosition(3L),
      PoseidonMerkleError.Encoding(
        PoseidonMerkleError.EncodingReason.Element(PoseidonMerkleError.ElementSubject.Root, PoseidonError.NonCanonical(254L))
      )                                          -> new JPoseidonMerkle.Encoding("the root is outside [0, r) (254 bits)"),
      PoseidonMerkleError.DepthMismatch(16L, 1L) -> new JPoseidonMerkle.DepthMismatch(16L, 1L)
    )
    expect
      .same(PoseidonMerkleErrorKind.values.toVector, cases.map(_._1.kind))
      .and(expect.same(cases.map(_._2), cases.map(c => Errors.poseidonMerkleError(c._1))))
      .and(
        expect.same(JPoseidonMerkle.Kind.values.toVector.filterNot(_ == JPoseidonMerkle.Kind.TYPE_MISMATCH), cases.map(_._2.kind))
      )
  }

  /** A list whose elements past the first must never be read: reading one stops the test with that index. */
  final private case class ReadPastRefusal(index: Int) extends RuntimeException(s"element $index was read past a refusal")
  private def onlyFirst[A](first: A): java.util.List[A] = new java.util.AbstractList[A] {
    def size: Int = 1000000
    def get(index: Int): A = if (index == 0) first else throw ReadPastRefusal(index)
  }

  pureTest("a refusal of the first element of a caller's list reads nothing past it") {
    def err[A, E](result: Result[A, E]): Option[E] = result match {
      case e: Result.Err[A, E] => Some(e.error())
      case _                   => None
    }
    val entry: java.util.Map.Entry[Array[Byte], Array[Byte]] = new java.util.AbstractMap.SimpleEntry(Array[Byte](0), new Array[Byte](31))
    expect
      .same(
        Some(new JMerkle.Encoding("leaf hash 0: InvalidLength(SHA-256,32,31)")),
        err(Proofs.merkleRoot(true, Algorithm.SHA_256, onlyFirst(new Array[Byte](31))))
      )
      .and(
        expect.same(
          Some(new JTrie.Encoding("value hash 0: InvalidLength(SHA-256,32,31)")),
          err(Proofs.trieRoot(Algorithm.SHA_256, KeyMode.fixed(1).toOption.get, onlyFirst(entry)))
        )
      )
  }

  pureTest("the trie claim checks refuse a trusted root of the wrong width as the reference does") {
    def err[A, E](result: Result[A, E]): Option[E] = result match {
      case e: Result.Err[A, E] => Some(e.error())
      case _                   => None
    }
    val fixed1 = KeyMode.fixed(1).toOption.get
    val refused = Some(new JTrie.Encoding("root: InvalidLength(SHA-256,32,33)"))
    val proof = xyz.kd5ujc.core.canonical.CanonicalValue.EmptyMap
    expect
      .same(
        refused,
        err(Proofs.trieVerify(Algorithm.SHA_256, fixed1, new Array[Byte](33), Array[Byte](0), java.util.Optional.empty(), proof))
      )
      .and(
        expect.same(
          refused,
          err(Proofs.triePrefixVerify(Algorithm.SHA_256, fixed1, new Array[Byte](33), Array.emptyByteArray, java.util.List.of(), proof))
        )
      )
  }

  pureTest("merkle_verify through the public API refuses a 31- or 33-byte head before an oversized claim") {
    def err[A, E](result: Result[A, E]): Option[E] = result match {
      case e: Result.Err[A, E] => Some(e.error())
      case _                   => None
    }
    // a leaf of 2^24 bytes weighs over MaxProofWeight: the head is checked first, so its width answers
    val claims = Value.bytes(new Array[Byte](1 << 24))
    val proof = Value.nul()
    def verify(root: Array[Byte]) = claims match {
      case ok: Result.Ok[Value.Bytes, ?] => err(Merkle.verifyLeaf(Algorithm.SHA_256, root, 1L, ok.value(), proof))
      case _                             => None
    }
    expect
      .same(Some(new JMerkle.Encoding("head.root: InvalidLength(SHA-256,32,31)")), verify(new Array[Byte](31)))
      .and(expect.same(Some(new JMerkle.Encoding("head.root: InvalidLength(SHA-256,32,33)")), verify(new Array[Byte](33))))
  }

  pureTest("the Java API's own arguments are named by their typed subjects") {
    val r = Fr.Modulus.bigInteger
    val proof = new Poseidon.MerkleProof(BigInteger.ONE, List(BigInteger.ZERO, r).asJava)
    val entry = new java.util.AbstractMap.SimpleEntry(BigInteger.ZERO, r)
    val inclusion = new Merkle.InclusionProof(0L, 1L, List.empty[Array[Byte]].asJava)
    def err[A, E](result: Result[A, E]): Option[E] = result match {
      case e: Result.Err[A, E] => Some(e.error())
      case _                   => None
    }
    expect
      .same(Some(new JPoseidonMerkle.Encoding("sibling 1 is outside [0, r) (254 bits)")), err(Proofs.poseidonProofCheck(proof)))
      .and(
        expect.same(
          Some(new JPoseidonMerkle.Encoding("leaf 0 is outside [0, r) (254 bits)")),
          err(Proofs.poseidonTreeRoot(2, List[java.util.Map.Entry[BigInteger, BigInteger]](entry).asJava))
        )
      )
      .and(
        expect.same(
          Some(new JPoseidonMerkle.Encoding("the leaf is outside [0, r) (1 bits)")),
          err(
            Proofs.poseidonVerifyInclusion(
              BigInteger.valueOf(-2),
              new Poseidon.MerkleProof(BigInteger.ZERO, List(BigInteger.ZERO).asJava),
              BigInteger.ZERO,
              1
            )
          )
        )
      )
      .and(
        expect.same(
          // the verifier's depth is checked before the leaf is read, and the path's length before a sibling
          Some(new JPoseidonMerkle.Depth(0L)),
          err(
            Proofs.poseidonVerifyInclusion(
              BigInteger.valueOf(-2),
              new Poseidon.MerkleProof(BigInteger.ZERO, List(BigInteger.ZERO).asJava),
              BigInteger.ZERO,
              0
            )
          )
        )
      )
      .and(
        expect.same(
          Some(new JPoseidonMerkle.DepthMismatch(2L, 1L)),
          err(
            Proofs.poseidonVerifyInclusion(
              BigInteger.ZERO,
              new Poseidon.MerkleProof(BigInteger.valueOf(5), List(BigInteger.valueOf(-1)).asJava),
              BigInteger.ZERO,
              2
            )
          )
        )
      )
      .and(
        expect.same(
          Some(new JMerkle.Encoding("root: InvalidLength(SHA-256,32,31)")),
          err(Proofs.verifyInclusion(true, Algorithm.SHA_256, new Array[Byte](31), new Array[Byte](32), inclusion))
        )
      )
      .and(
        expect.same(
          Some(new JMerkle.Encoding("leaf hash 1: InvalidLength(SHA-256,32,31)")),
          err(Proofs.merkleRoot(true, Algorithm.SHA_256, List(new Array[Byte](32), new Array[Byte](31)).asJava))
        )
      )
  }
}
