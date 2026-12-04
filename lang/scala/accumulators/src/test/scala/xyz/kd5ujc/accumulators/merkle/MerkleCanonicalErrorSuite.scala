package xyz.kd5ujc.accumulators.merkle

import xyz.kd5ujc.core.canonical.{CanonicalError, IntegerBound, SchemaReason}
import xyz.kd5ujc.core.hash.Sha256

import weaver.FunSuite

object MerkleCanonicalErrorSuite extends FunSuite {
  test("canonical proof encoders retain the schema refusal without a Merkle text round-trip") {
    val expected = Left(
      CanonicalError.TypeMismatch(
        SchemaReason.IntegerRange(false, 0, Some(IntegerBound.of(BigInt(0))), Some(IntegerBound.of(BigInt(Long.MaxValue))))
      )
    )
    expect
      .same(expected, MerkleCodec.inclusionCanonical[Sha256].canonical(InclusionProof[Sha256](-1, 1, Vector.empty)))
      .and(expect.same(expected, MerkleCodec.inclusionCanonical[Sha256].canonical(InclusionProof[Sha256](0, -1, Vector.empty))))
      .and(expect.same(expected, MerkleCodec.consistencyCanonical[Sha256].canonical(ConsistencyProof[Sha256](-1, 1, Vector.empty))))
      .and(expect.same(expected, MerkleCodec.consistencyCanonical[Sha256].canonical(ConsistencyProof[Sha256](0, -1, Vector.empty))))
  }
}
