package xyz.kd5ujc.accumulators.poseidon

import xyz.kd5ujc.accumulators.{ProofFixture, ProofInput}
import xyz.kd5ujc.core.canonical.{BuiltValues, CanonicalValue}
import xyz.kd5ujc.core.hash.{Fr, PoseidonError}
import xyz.kd5ujc.models.poseidon.{PoseidonMerkleProof => Wire}

import weaver.FunSuite

/** Each Poseidon Merkle `Encoding` refusal is its exact reason, retaining the field's or the decoder's cause. */
object PoseidonMerkleErrorSuite extends FunSuite {
  import PoseidonMerkleError.{ElementSubject, EncodingReason}

  test("a sibling outside the field is the element's refusal, named by its index, retaining the field's bit length") {
    val r = PoseidonError.NonCanonical(Fr.Modulus.bitLength.toLong)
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
    val cause = Wire.codec.decoder.decode(wire).swap.toOption
    expect(cause.isDefined, "the schema bounds siblings below r")
      .and(
        expect.same(
          cause.map(c => PoseidonMerkleError.Encoding(EncodingReason.Decode(c))),
          PoseidonMerkleProof.fromCanonical(wire).swap.toOption
        )
      )
  }

  test("a heavy input is refused by the limit and a malformed one retains the decoder's failure") {
    val heavy = ProofFixture.get(BuiltValues.build(BuiltValues.ofWeight(ProofInput.MaxProofWeight + 1)))
    val cause = Wire.codec.decoder.decode(CanonicalValue.EmptyMap).swap.toOption
    expect
      .same(
        Left(PoseidonMerkleError.Encoding(EncodingReason.ProofWeight(ProofInput.MaxProofWeight))),
        PoseidonMerkleProof.fromCanonical(heavy)
      )
      .and(expect(cause.isDefined, "an empty map is not a proof"))
      .and(
        expect.same(
          cause.map(c => PoseidonMerkleError.Encoding(EncodingReason.Decode(c))),
          PoseidonMerkleProof.fromCanonical(CanonicalValue.EmptyMap).swap.toOption
        )
      )
  }
}
