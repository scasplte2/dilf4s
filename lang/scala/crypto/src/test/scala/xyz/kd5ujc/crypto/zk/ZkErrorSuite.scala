package xyz.kd5ujc.crypto.zk

import xyz.kd5ujc.crypto.zk.Groth16Error.{Framing, InvalidReason, ProofCoordinate, ProofPoint, Subject}
import xyz.kd5ujc.crypto.zk.ZkError.{Coordinate, Encoding, Group, MalformedReason, PointReason}
import xyz.kd5ujc.models.crypto_errors.{Groth16ErrorKind, ZkErrorKind}

import scodec.bits.ByteVector
import weaver.SimpleIOSuite

/** The reference's BN254 and Groth16 refusals, each with its exact structured reason. */
object ZkErrorSuite extends SimpleIOSuite {

  private def word(x: BigInt): ByteVector = Bn254.be32(x)
  private val g1: ByteVector = word(1) ++ word(2)
  private val g2: ByteVector = Bn254.encodeG2(Some(Sp1Groth16.VerifyingKey.gamma))

  /** On the twist, outside the order-r subgroup (x = 2 + i), in EIP-197 order. */
  private val nonSubgroup: ByteVector = word(1) ++ word(2) ++
    word(BigInt("19659275751359636165940301690575149581329631496732780143538578556285923319774")) ++
    word(BigInt("7292567877523311580221095596750716176434782432868683424513645834767876293070"))

  private def malformed(r: MalformedReason): Either[ZkError, Nothing] = Left(ZkError.Malformed(r))
  private def invalid(r:   PointReason): Either[ZkError, Nothing] = Left(ZkError.InvalidPoint(r))

  pureTest("BN254 decoding names the encoding and exact widths, the coordinate not below p, and the group off its curve") {
    val g2Words = Vector(Coordinate.G2XImag, Coordinate.G2XReal, Coordinate.G2YImag, Coordinate.G2YReal)
    g2Words.zipWithIndex
      .foldLeft(expect.same(4, g2Words.size)) {
        case (acc, (coordinate, i)) =>
          acc.and(expect.same(malformed(MalformedReason.NonCanonical(coordinate)), Bn254.decodeG2(g2.patch(32L * i, word(Bn254.P)))))
      }
      .and(expect.same(malformed(MalformedReason.Width(Encoding.G1Point, 64, 63)), Bn254.decodeG1(g1.drop(1))))
      .and(expect.same(malformed(MalformedReason.Width(Encoding.G2Point, 128, 129)), Bn254.decodeG2(g2 :+ 0.toByte)))
      .and(expect.same(malformed(MalformedReason.NonCanonical(Coordinate.G1X)), Bn254.decodeG1(word(Bn254.P) ++ word(2))))
      .and(expect.same(malformed(MalformedReason.NonCanonical(Coordinate.G1Y)), Bn254.decodeG1(word(1) ++ word(Bn254.P))))
      .and(expect.same(invalid(PointReason.NotOnCurve(Group.G1)), Bn254.decodeG1(word(1) ++ word(3))))
      .and(expect.same(invalid(PointReason.NotOnCurve(Group.G2)), Bn254.decodeG2(g2.update(127, (g2(127) ^ 1).toByte))))
      .and(expect.same(invalid(PointReason.NotInSubgroup), Bn254.decodeG2(nonSubgroup)))
      .and(expect.same(malformed(MalformedReason.PairingInputWidth(191)), Bn254.ecPairing(ByteVector.low(191))))
  }

  pureTest("BN254 constructors name the first coordinate outside [0, p)") {
    expect
      .same(malformed(MalformedReason.NonCanonical(Coordinate.Fp2Real)), Bn254.Fp2.from(Bn254.P, Bn254.P))
      .and(expect.same(malformed(MalformedReason.NonCanonical(Coordinate.Fp2Real)), Bn254.Fp2.from(-1, 0)))
      .and(expect.same(malformed(MalformedReason.NonCanonical(Coordinate.Fp2Imag)), Bn254.Fp2.from(0, Bn254.P)))
      .and(expect.same(malformed(MalformedReason.NonCanonical(Coordinate.G1X)), Bn254.G1.from(Bn254.P, Bn254.P)))
      .and(expect.same(malformed(MalformedReason.NonCanonical(Coordinate.G1Y)), Bn254.G1.from(1, Bn254.P)))
      .and(expect.same(invalid(PointReason.NotOnCurve(Group.G2)), Bn254.G2.from(Bn254.Fp2.One, Bn254.Fp2.One)))
  }

  pureTest("the reference engine refuses widths by their encoding, scalars included") {
    val e = Bn254Engine.reference
    expect
      .same(malformed(MalformedReason.Width(Encoding.G1Point, 64, 0)), e.add(ByteVector.empty, g1))
      .and(expect.same(malformed(MalformedReason.Width(Encoding.Scalar, 32, 31)), e.mul(g1, word(2).drop(1))))
      .and(expect.same(malformed(MalformedReason.Width(Encoding.G2Point, 128, 127)), e.pairing(Vector(g1 -> g2.drop(1)))))
      .and(expect.same(invalid(PointReason.NotInSubgroup), e.pairing(Vector(g1 -> nonSubgroup))))
  }

  pureTest("Groth16 names the shape it refuses, the identity point, the input outside Fr, and retains the BN254 reason") {
    val vk = Sp1Groth16.VerifyingKey
    val inputs = Vector.fill(vk.publicInputs)(BigInt(0))
    val proof = Bn254.encodeG1(Some(Bn254.G1(1, 2))) ++ g2 ++ Bn254.encodeG1(Some(Bn254.G1(1, 2)))
    val verify = Groth16.verify(Bn254Engine.reference)(vk, _, _)
    def malformedProof(r: Groth16Error.MalformedReason) = Left(Groth16Error.Malformed(r))
    def invalidProof(r:   InvalidReason) = Left(Groth16Error.InvalidProof(r))
    expect
      .same(malformedProof(Groth16Error.MalformedReason.Width(Subject.Proof, 256, 255)), verify(proof.drop(1), inputs))
      .and(expect.same(invalidProof(InvalidReason.Identity(ProofPoint.B)), verify(proof.patch(64, ByteVector.low(128)), inputs)))
      .and(expect.same(invalidProof(InvalidReason.Identity(ProofPoint.C)), verify(proof.patch(192, ByteVector.low(64)), inputs)))
      .and(
        expect.same(
          malformedProof(Groth16Error.MalformedReason.NonCanonical(ProofCoordinate.AY)),
          verify(proof.patch(32, word(Bn254.P)), inputs)
        )
      )
      .and(expect.same(malformedProof(Groth16Error.MalformedReason.InputCount(5, 4)), verify(proof, inputs.drop(1))))
      .and(expect.same(invalidProof(InvalidReason.InputNotInField(3)), verify(proof, inputs.updated(3, Bn254.R))))
      .and(expect.same(invalidProof(InvalidReason.InputNotInField(1)), verify(proof, inputs.updated(1, BigInt(-1)).updated(3, Bn254.R))))
      .and(
        expect.same(
          invalidProof(InvalidReason.Curve(PointReason.NotOnCurve(Group.G1))),
          verify(proof.patch(192, word(1) ++ word(3)), inputs)
        )
      )
      .and(
        expect.same(
          Left(Groth16Error.Malformed(Groth16Error.MalformedReason.EmptyIc)),
          Groth16VerifyingKey.from(vk.alpha, vk.beta, vk.gamma, vk.delta, Vector.empty)
        )
      )
  }

  pureTest("a BN254 refusal inside Groth16 keeps its reason and its side: malformed stays malformed, invalid is an invalid proof") {
    val width = MalformedReason.Width(Encoding.G1Point, 64, 1)
    expect
      .same(Groth16Error.Malformed(Groth16Error.MalformedReason.Curve(width)), Groth16Error.of(ZkError.Malformed(width)))
      .and(
        expect.same(
          Groth16Error.InvalidProof(InvalidReason.Curve(PointReason.NotInSubgroup)),
          Groth16Error.of(ZkError.InvalidPoint(PointReason.NotInSubgroup))
        )
      )
  }

  pureTest("each case has its generated kind, and presentation renders the structured reason and the retained cause") {
    val cause = new IllegalStateException("native detail")
    val native = ZkError.Malformed(MalformedReason.GnarkFailure(cause))
    val zk = Vector(ZkError.Malformed(MalformedReason.GnarkNonCanonical), ZkError.InvalidPoint(PointReason.GnarkNotOnCurve))
    val groth16 = Vector(
      Groth16Error.Malformed(Groth16Error.MalformedReason.EmptyIc),
      Groth16Error.InvalidProof(InvalidReason.Identity(ProofPoint.A)),
      Groth16Error.PairingCheckFailed,
      Groth16Error.Rejected(Framing.VkRoot)
    )
    expect
      .same(ZkErrorKind.values.toVector, zk.map(_.kind))
      .and(expect.same(Groth16ErrorKind.values.toVector, groth16.map(_.kind)))
      .and(expect.same("gnark: native detail", native.message))
      .and(native match {
        case ZkError.Malformed(MalformedReason.GnarkFailure(retained)) =>
          expect(retained eq cause, "the native failure is the cause itself")
        case other => failure(s"expected a retained native failure, got $other")
      })
      .and(expect.same("gnark failed with code 7", ZkError.Malformed(MalformedReason.GnarkCode(7)).message))
      .and(
        expect
          .same("G2 x.imag is not a canonical field element", ZkError.Malformed(MalformedReason.NonCanonical(Coordinate.G2XImag)).message)
      )
      .and(expect.same("a scalar must be 32 bytes, got 31", ZkError.Malformed(MalformedReason.Width(Encoding.Scalar, 32, 31)).message))
      .and(expect.same("G2 point is not in the order-r subgroup", ZkError.InvalidPoint(PointReason.NotInSubgroup).message))
      .and(expect.same("A is the identity", groth16(1).message))
      .and(expect.same("wrong VK root", groth16(3).message))
      .and(expect.same("public input 2 is not in Fr", Groth16Error.InvalidProof(InvalidReason.InputNotInField(2)).message))
  }
}
