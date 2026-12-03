package xyz.kd5ujc.accumulators.trie

import xyz.kd5ujc.accumulators.{ProofFixture, ProofInput}
import xyz.kd5ujc.core.canonical.{BuiltValues, CanonicalValue, DecodeFailure, DecodeReason, ValueKind}
import xyz.kd5ujc.core.hash.{Digest, HashError, Hasher, Sha256}
import xyz.kd5ujc.models.{trie => W}

import scodec.bits.{BitVector, ByteVector, hex}
import weaver.FunSuite

/** Each trie refusal is its exact case, with its typed reason, its digests' bytes and its retained cause. */
object TrieErrorSuite extends FunSuite {
  import TrieError.{DigestSubject, EncodingReason, ProofReason, Query, RecordField}

  private val T = TrieHashing[Sha256]
  private val H = Hasher[Sha256]
  private val fixed2 = ProofFixture.get(KeyMode.fixed(2))
  private val variable4 = ProofFixture.get(KeyMode.variable(4))
  private def value(i: Int): Digest[Sha256] = T.value(ByteVector.fromInt(i))
  private val trie = ProofFixture.get(Trie.fromEntries[Sha256](fixed2, List(hex"0001" -> value(1), hex"8000" -> value(2))))
  private val short = HashError.InvalidLength(H.algorithm, 32L, 31L)
  private def records(rs: W.TrieRecord*): CanonicalValue = ProofFixture.get(W.TrieProof.codec.encode(rs.toVector))
  private val stub = W.TrieStub(value(1).bytes)

  test("a proof of another trie names both roots' bytes") {
    val proof = ProofFixture.get(trie.prove(List(hex"0001")))
    val other = value(9)
    expect.same(Left(TrieError.RootMismatch(other.bytes, trie.root.bytes)), TrieProofs.verify(fixed2, other, proof).map(_ => ()))
  }

  test("a mismatch holds a detached copy of the trusted root, never a view of the caller's buffer") {
    val proof = ProofFixture.get(trie.prove(List(hex"0001")))
    val buffer = Array.fill[Byte](1 << 16)(7)
    val trusted = ProofFixture.get(Digest.fromBytes[Sha256](ByteVector.view(buffer).slice(1024L, 1056L)))
    val refused = TrieProofs.verify(fixed2, trusted, proof).map(_ => ())
    // the caller reuses its buffer after the refusal: the refusal must not change with it
    buffer.update(1024, 8.toByte)
    expect.same(Left(TrieError.RootMismatch(ByteVector.fill(32)(7), trie.root.bytes)), refused)
  }

  test("a stub on the query is NotCovered, by the query's kind") {
    val proof = ProofFixture.get(trie.prove(List(hex"0001")))
    val verified = ProofFixture.get(TrieProofs.verify(fixed2, trie.root, proof))
    expect
      .same(Left(TrieError.NotCovered(Query.Key)), verified.holds(hex"8000".bits, None))
      .and(expect.same(Left(TrieError.NotCovered(Query.Prefix)), verified.listsPrefix(BitVector.empty, Nil)))
      .and(expect.same(Left(TrieError.NotCovered(Query.Range)), verified.listsRange(BitVector.empty, None, Nil)))
  }

  test("decoding names the record fault and retains the digest refusal") {
    val heavy = ProofFixture.get(BuiltValues.build(BuiltValues.ofWeight(ProofInput.MaxProofWeight + 1)))
    val notRecords = CanonicalValue.EmptyMap
    expect
      .same(Left(TrieError.Encoding(EncodingReason.ProofWeight(ProofInput.MaxProofWeight))), TrieProofs.decode[Sha256](heavy))
      .and(
        expect.same(
          Left(
            TrieError.Encoding(EncodingReason.Decode(DecodeFailure(Nil, DecodeReason.ExpectedType(Vector(ValueKind.Array), ValueKind.Map))))
          ),
          TrieProofs.decode[Sha256](notRecords)
        )
      )
      .and(
        expect.same(
          Left(TrieError.Encoding(EncodingReason.InvalidDigest(DigestSubject.Record(0, RecordField.StubHash), short))),
          TrieProofs.decode[Sha256](records(W.TrieStub(ByteVector.fill(31)(1))))
        )
      )
      .and(
        expect.same(
          Left(TrieError.Encoding(EncodingReason.InvalidDigest(DigestSubject.Record(0, RecordField.BranchValue), short))),
          TrieProofs.decode[Sha256](
            records(W.TrieBranch(W.TrieSegment(0L, ByteVector.empty), Some(ByteVector.fill(31)(1)), W.TrieChildren.Left), stub)
          )
        )
      )
      .and(
        expect.same(
          Left(TrieError.Encoding(EncodingReason.InvalidDigest(DigestSubject.Record(2, RecordField.LeafValue), short))),
          TrieProofs.decode[Sha256](
            records(
              W.TrieBranch(W.TrieSegment(0L, ByteVector.empty), None, W.TrieChildren.Both),
              stub,
              W.TrieLeaf(W.TrieSegment(0L, ByteVector.empty), ByteVector.fill(31)(1))
            )
          )
        )
      )
      .and(
        expect.same(
          Left(TrieError.Encoding(EncodingReason.UnfinishedBranches)),
          TrieProofs.decode[Sha256](records(W.TrieBranch(W.TrieSegment(0L, ByteVector.empty), None, W.TrieChildren.Both), stub))
        )
      )
      .and(expect.same(Left(TrieError.Encoding(EncodingReason.TrailingRecords)), TrieProofs.decode[Sha256](records(stub, stub))))
      .and(
        expect.same(
          Left(TrieError.Encoding(EncodingReason.SegmentLength(9L, 1L))),
          TrieProofs.decode[Sha256](records(W.TrieLeaf(W.TrieSegment(9L, ByteVector(0)), value(1).bytes)))
        )
      )
  }

  test("the JLVM claim checks refuse a root of the wrong length and a null entry, retaining their causes") {
    val proof = ProofFixture.get(trie.prove(List(hex"0001")).flatMap(TrieProofs.encode))
    expect
      .same(
        Left(TrieError.Encoding(EncodingReason.InvalidDigest(DigestSubject.Root, short))),
        TrieProofs.verifyClaim[Sha256](fixed2, ByteVector.fill(31)(0), hex"0001", None, proof)
      )
      .and(
        expect.same(
          Left(TrieError.Encoding(EncodingReason.NullEntryValue)),
          TrieProofs.verifyPrefixClaims[Sha256](fixed2, trie.root.bytes, ByteVector.empty, List(hex"0001" -> CanonicalValue.CNull), proof)
        )
      )
  }

  test("the JLVM claim checks take the caller's arguments in order, the root's width first, before the proof") {
    val junk = CanonicalValue.CNull
    val badKey = hex"000102"
    expect
      .same(
        Left(TrieError.Encoding(EncodingReason.InvalidDigest(DigestSubject.Root, short))),
        TrieProofs.verifyClaim[Sha256](fixed2, ByteVector.fill(31)(0), badKey, None, junk)
      )
      .and(
        expect.same(
          Left(TrieError.Encoding(EncodingReason.InvalidDigest(DigestSubject.Root, short))),
          TrieProofs
            .verifyPrefixClaims[Sha256](fixed2, ByteVector.fill(31)(0), ByteVector.empty, List(badKey -> CanonicalValue.CNull), junk)
        )
      )
      .and(
        expect.same(
          Left(TrieError.InvalidKey(TrieError.KeyReason.FixedLength(2, 3L))),
          TrieProofs.verifyClaim[Sha256](fixed2, trie.root.bytes, badKey, None, junk)
        )
      )
  }

  test("a branch past the mode's keys and a lazy segment are refused by their own reasons") {
    val branch = ProofNode.PBranch[Sha256](BitVector.low(16), None, Some(ProofNode.Stub(value(1))), Some(ProofNode.Stub(value(2))))
    val leaf = ProofNode.PLeaf[Sha256](BitVector.low(40), value(1))
    expect
      .same(
        Left(TrieError.InvalidProof(ProofReason.BranchSegment(16L, fixed2))),
        TrieProofs.verify(fixed2, value(0), TrieProof(Some(branch)))
      )
      .and(
        expect.same(
          Left(TrieError.InvalidProof(ProofReason.LeafSegment(40L, variable4))),
          TrieProofs.verify(variable4, value(0), TrieProof(Some(leaf)))
        )
      )
  }

  test("diagnostics render the typed reasons at the boundary") {
    expect
      .same("fixed(2) mode needs 2-byte keys, got 1", TrieError.InvalidKey(TrieError.KeyReason.FixedLength(2, 1L)).message)
      .and(
        expect
          .same("root: InvalidLength(SHA-256,32,31)", TrieError.Encoding(EncodingReason.InvalidDigest(DigestSubject.Root, short)).message)
      )
      .and(expect.same("the range", TrieError.NotCovered(Query.Range).message))
      .and(expect.same("no node under ab", TrieError.MissingNode(ByteVector(0xab)).message))
  }
}
