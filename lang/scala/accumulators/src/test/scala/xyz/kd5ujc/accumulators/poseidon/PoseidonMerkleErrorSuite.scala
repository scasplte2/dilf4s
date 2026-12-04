package xyz.kd5ujc.accumulators.poseidon

import xyz.kd5ujc.accumulators.{ProofFixture, ProofInput}
import xyz.kd5ujc.core.canonical.{BuiltValues, CanonicalValue, DecodeFailure, DecodeReason, IntegerBound, Preview}
import xyz.kd5ujc.core.hash.{Fr, PoseidonError}
import xyz.kd5ujc.models.codec_errors.PathSegment

import weaver.FunSuite

/** Each Poseidon Merkle `Encoding` refusal is its exact reason, retaining the field's or the decoder's cause. */
object PoseidonMerkleErrorSuite extends FunSuite {
  import PoseidonMerkleError.{ElementSubject, EncodingReason}

  test("a sibling outside the field is the element's refusal, named by its index, retaining the field's bit length") {
    val r = PoseidonError.NonCanonical(false, Fr.Modulus.bitLength.toLong)
    val refused = PoseidonMerkleProof.element(ElementSubject.Sibling(1))(r)
    expect
      .same(Left(r), Fr.from(Fr.Modulus))
      .and(expect.same(PoseidonMerkleError.Encoding(EncodingReason.Element(ElementSubject.Sibling(1), r)), refused))
      .and(expect.same("sibling 1 is outside [0, r) (254 bits)", refused.message))
  }

  test("on the wire, a sibling outside the field is the schema's refusal, retained as the decoder's failure") {
    val wire = ProofFixture.get(
      CanonicalValue
        .int(Fr.Modulus)
        .flatMap(r => CanonicalValue.array(Vector(CanonicalValue.CInt(0), r)))
        .flatMap(siblings => CanonicalValue.map(List("position" -> CanonicalValue.CInt(1), "siblings" -> siblings)))
    )
    val bound = DecodeReason.IntegerRange(false, 254, Some(IntegerBound.of(BigInt(0))), Some(IntegerBound.of(Fr.Modulus - 1)))
    expect.same(
      Left(
        PoseidonMerkleError.Encoding(
          EncodingReason.Decode(DecodeFailure(List(PathSegment.Key(Preview.of("siblings")), PathSegment.Index(1)), bound))
        )
      ),
      PoseidonMerkleProof.fromCanonical(wire)
    )
  }

  test("more siblings than the depth limit is a Position refusal that names the sibling count") {
    val deep = PoseidonMerkleProof.from(BigInt(0), Vector.fill(PoseidonMerkleTree.MaxDepth + 1)(Fr.Zero))
    expect
      .same(Left(PoseidonMerkleError.Position(false, 0L, 257L)), deep)
      .and(expect.same(Left("257 siblings, more than 256"), deep.left.map(_.message)))
  }

  test("a heavy input is refused by the limit and a malformed one retains the decoder's failure") {
    val heavy = ProofFixture.get(BuiltValues.build(BuiltValues.ofWeight(ProofInput.MaxProofWeight + 1)))
    expect
      .same(
        Left(PoseidonMerkleError.Encoding(EncodingReason.ProofWeight(ProofInput.MaxProofWeight))),
        PoseidonMerkleProof.fromCanonical(heavy)
      )
      .and(
        expect.same(
          Left(PoseidonMerkleError.Encoding(EncodingReason.Decode(DecodeFailure(Nil, DecodeReason.MissingKey(Preview.of("position")))))),
          PoseidonMerkleProof.fromCanonical(CanonicalValue.EmptyMap)
        )
      )
  }
}
