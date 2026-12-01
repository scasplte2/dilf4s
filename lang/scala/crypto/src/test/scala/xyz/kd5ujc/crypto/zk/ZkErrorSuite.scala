package xyz.kd5ujc.crypto.zk

import cats.syntax.all._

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
          invalidProof(InvalidReason.Curve(ZkError.InvalidPoint(PointReason.NotOnCurve(Group.G1)))),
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

  /** An engine whose every operation returns `refusal`, the same instance each time. */
  private def refusing(refusal: ZkError): Bn254Engine = new Bn254Engine {
    def add(a:      ByteVector, b: ByteVector): Either[ZkError, ByteVector] = Left(refusal)
    def mul(p:      ByteVector, k: ByteVector): Either[ZkError, ByteVector] = Left(refusal)
    def pairing(ps: Vector[(ByteVector, ByteVector)]): Either[ZkError, Boolean] = Left(refusal)
  }

  pureTest("Groth16 retains the engine's own BN254 refusal: a malformed encoding is malformed, an invalid point an invalid proof") {
    val vk = Sp1Groth16.VerifyingKey
    val proof = Bn254.encodeG1(Some(Bn254.G1(1, 2))) ++ g2 ++ Bn254.encodeG1(Some(Bn254.G1(1, 2)))
    val inputs = Vector.fill(vk.publicInputs)(BigInt(0))
    val detail = new IllegalStateException("native detail")
    val malformed: ZkError.Malformed = ZkError.Malformed(MalformedReason.GnarkFailure(detail))
    val invalid: ZkError.InvalidPoint = ZkError.InvalidPoint(PointReason.NotInSubgroup)
    val retained = (Groth16.verify(refusing(malformed))(vk, proof, inputs), Groth16.verify(refusing(invalid))(vk, proof, inputs)) match {
      case (
            Left(Groth16Error.Malformed(Groth16Error.MalformedReason.Curve(m))),
            Left(Groth16Error.InvalidProof(InvalidReason.Curve(i)))
          ) =>
        expect(m eq malformed, "the malformed refusal is the engine's").and(expect(i eq invalid, "the invalid refusal is the engine's"))
      case other => failure(s"expected both refusals retained, got $other")
    }
    retained
      .and(
        expect.same(
          Left(Groth16Error.Malformed(Groth16Error.MalformedReason.Curve(malformed))),
          Groth16.verify(refusing(malformed))(vk, proof, inputs)
        )
      )
      .and(expect.same(Groth16Error.InvalidProof(InvalidReason.Curve(invalid)), Groth16Error.of(invalid)))
  }

  pureTest("gnark's statuses map to their exact refusals per operation, and a failure it throws is retained as the cause") {
    def status(code: Int): Bn254Engine.Perform = (_, _, _, _) => code
    val thrown = new IllegalStateException("native detail")
    val throwing = Bn254Engine.native((_, _, _, _) => Left[Throwable, Int](thrown).toTry.get)
    def onEach(engine: Bn254Engine) =
      (engine.add(g1, g1), engine.mul(g1, word(2)), engine.pairing(Vector(g1 -> g2)))
    def all(e: ZkError) = (Left(e), Left(e), Left(e))
    // an addition's input is 128 bytes, a multiplication's 96, one pair 192
    def pairingOnly(status: Int, pairing: ZkError) =
      (
        Left(ZkError.Malformed(MalformedReason.GnarkUnexpected(ZkError.Operation.Add, status, 128))),
        Left(ZkError.Malformed(MalformedReason.GnarkUnexpected(ZkError.Operation.Mul, status, 96))),
        Left(pairing)
      )
    val notInField = ZkError.Malformed(MalformedReason.GnarkNonCanonical)
    expect
      .same(all(notInField), onEach(Bn254Engine.native(status(2))))
      .and(
        expect.same(
          (
            Left(ZkError.InvalidPoint(PointReason.GnarkUnexpected(ZkError.Operation.Add, 3, 128))),
            Left(ZkError.InvalidPoint(PointReason.GnarkUnexpected(ZkError.Operation.Mul, 3, 96))),
            Left(ZkError.InvalidPoint(PointReason.NotInSubgroup))
          ),
          onEach(Bn254Engine.native(status(3)))
        )
      )
      .and(
        expect.same(
          (
            Left(ZkError.InvalidPoint(PointReason.NotOnCurve(Group.G1))),
            Left(ZkError.InvalidPoint(PointReason.NotOnCurve(Group.G1))),
            Left(ZkError.InvalidPoint(PointReason.GnarkNotOnCurve))
          ),
          onEach(Bn254Engine.native(status(4)))
        )
      )
      .and(expect.same(pairingOnly(1, ZkError.Malformed(MalformedReason.GnarkPairingLength(192))), onEach(Bn254Engine.native(status(1)))))
      .and(expect.same(pairingOnly(5, ZkError.Malformed(MalformedReason.GnarkPairingError)), onEach(Bn254Engine.native(status(5)))))
      .and(
        expect.same(
          (
            Left(ZkError.Malformed(MalformedReason.GnarkOutputLength(64))),
            Left(ZkError.Malformed(MalformedReason.GnarkOutputLength(64))),
            Left(ZkError.Malformed(MalformedReason.GnarkOutputLength(32)))
          ),
          onEach(Bn254Engine.native(status(6)))
        )
      )
      .and(
        expect.same(
          (
            Left(ZkError.Malformed(MalformedReason.GnarkUnexpected(ZkError.Operation.Add, 99, 128))),
            Left(ZkError.Malformed(MalformedReason.GnarkUnexpected(ZkError.Operation.Mul, 99, 96))),
            Left(ZkError.Malformed(MalformedReason.GnarkUnexpected(ZkError.Operation.Pairing, 99, 192)))
          ),
          onEach(Bn254Engine.native(status(99)))
        )
      )
      .and(expect.same(all(ZkError.Malformed(MalformedReason.GnarkFailure(thrown))), onEach(throwing)))
      .and {
        // the native method failing to link is fatal to NonFatal, and still a typed refusal here
        val unlinked = new UnsatisfiedLinkError("no gnark")
        Bn254Engine.native((_, _, _, _) => Left[Throwable, Int](unlinked).toTry.get).add(g1, g1) match {
          case Left(ZkError.Malformed(MalformedReason.GnarkFailure(retained))) =>
            expect(retained eq unlinked, "the link failure is the cause")
          case other => failure(s"expected the link failure retained, got $other")
        }
      }
      .and(throwing.add(g1, g1) match {
        case Left(ZkError.Malformed(MalformedReason.GnarkFailure(retained))) =>
          expect(retained eq thrown, "the thrown failure is the cause")
        case other => failure(s"expected the thrown failure retained, got $other")
      })
      .and(expect.same(Right(true), Bn254Engine.native(status(2)).pairing(Vector.empty)))
  }

  test("gnark unregistered by its loader is refused as unavailable, by whether its build covers the platform") {
    import Bn254Engine.{GnarkUnavailability, GnarkUnavailable}
    val succeed: Bn254Engine.Perform = (_, _, _, _) => 0
    val load = (registered: Boolean, supported: Boolean) =>
      Bn254Engine.loadGnark[cats.effect.IO](cats.effect.IO.pure(registered), cats.effect.IO.pure(supported), succeed).attempt
    (load(false, true), load(false, false), load(true, false)).mapN { (unregistered, unsupported, loaded) =>
      expect
        .same(Left(GnarkUnavailable(GnarkUnavailability.NotRegistered)), unregistered)
        .and(expect.same(Left(GnarkUnavailable(GnarkUnavailability.UnsupportedPlatform)), unsupported))
        .and(expect.same(Right(Right(ByteVector.low(64))), loaded.map(_.add(g1, g1))))
        .and(expect.same(true, Bn254Engine.supportedPlatform("Linux", "amd64")))
        .and(expect.same(true, Bn254Engine.supportedPlatform("Mac OS X", "aarch64")))
        .and(expect.same(false, Bn254Engine.supportedPlatform("Windows 11", "amd64")))
        .and(expect.same(false, Bn254Engine.supportedPlatform("Linux", "riscv64")))
    }
  }

  pureTest("each case has its generated kind, and presentation renders the structured reason") {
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
      .and(
        expect.same(
          "gnark: native detail",
          ZkError.Malformed(MalformedReason.GnarkFailure(new IllegalStateException("native detail"))).message
        )
      )
      .and(
        expect.same("gnark: the native call failed", ZkError.Malformed(MalformedReason.GnarkFailure(new IllegalStateException())).message)
      )
      .and(
        expect.same(
          "gnark's addition of 128 input bytes returned status 5",
          ZkError.Malformed(MalformedReason.GnarkUnexpected(ZkError.Operation.Add, 5, 128)).message
        )
      )
      .and(expect.same("gnark refused a 32-byte output buffer", ZkError.Malformed(MalformedReason.GnarkOutputLength(32)).message))
      .and(
        expect
          .same("G2 x.imag is not a canonical field element", ZkError.Malformed(MalformedReason.NonCanonical(Coordinate.G2XImag)).message)
      )
      .and(expect.same("a scalar must be 32 bytes, got 31", ZkError.Malformed(MalformedReason.Width(Encoding.Scalar, 32, 31)).message))
      .and(expect.same("G2 point is not in the order-r subgroup", ZkError.InvalidPoint(PointReason.NotInSubgroup).message))
      .and(
        expect.same(
          "G1 point is not on the curve",
          Groth16Error.InvalidProof(InvalidReason.Curve(ZkError.InvalidPoint(PointReason.NotOnCurve(Group.G1)))).message
        )
      )
      .and(expect.same("A is the identity", groth16(1).message))
      .and(expect.same("wrong VK root", groth16(3).message))
      .and(expect.same("public input 2 is not in Fr", Groth16Error.InvalidProof(InvalidReason.InputNotInField(2)).message))
  }
}
