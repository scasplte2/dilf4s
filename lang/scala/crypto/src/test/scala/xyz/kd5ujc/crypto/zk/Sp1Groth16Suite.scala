package xyz.kd5ujc.crypto.zk

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Paths}

import cats.effect.{IO, Resource}
import cats.syntax.all._

import io.circe.parser
import scodec.bits.ByteVector
import weaver.{Expectations, IOSuite}

/**
 * Real SP1 v6.1.0 Groth16 proofs (metakit fixtures) and adversarial mutations of them, on one BN254 engine. The engine
 * and the fixtures are acquired as the suite's shared resource, so nothing is loaded while the suite object initialises.
 */
abstract class Sp1Groth16Checks extends IOSuite {

  import Sp1Groth16Checks.{Env, Fixture}

  type Res = Env

  /** The engine under test. */
  def engine: Resource[IO, Bn254Engine]

  /** How the engine refuses a pairing's G1 point off the curve: the reference names the group, gnark does not. */
  def offCurveInPairing: ZkError.PointReason

  def sharedResource: Resource[IO, Env] =
    engine.evalMap(e => IO.blocking(Env(e, fixture("sp1-groth16-premium.json"), fixture("sp1-groth16-shielded.json"))))

  /** A test on the engine and fixtures, run inside IO so a failure stays in the test. */
  private def envTest(name: String)(body: Env => Expectations): Unit = test(name)(env => IO(body(env)))

  private def fixture(name: String): Fixture = {
    val m = parser
      .parse(new String(Files.readAllBytes(Paths.get("docs", "test-vectors", "zk", name)), UTF_8))
      .flatMap(_.as[Map[String, io.circe.Json]])
      .toOption
      .get
    def hx(k: String) = ByteVector.fromValidHex(m(k).asString.get.stripPrefix("0x"))
    Fixture(hx("vkey"), hx("publicValues"), hx("proofBytes"))
  }

  private def flip(b: ByteVector, i: Long) = b.update(i, (b(i) ^ 1).toByte)
  private val proofBase = 4L + 32L * 3
  private def setWord(b: ByteVector, idx: Int, v: BigInt) = b.patch(proofBase + 32L * idx, Bn254.be32(v))
  private def word(b:    ByteVector, idx: Int) = BigInt(1, b.slice(proofBase + 32L * idx, proofBase + 32L * (idx + 1)).toArray)

  pureTest("the SP1 verifying key is well formed: G1 points on the curve, G2 points in the subgroup") {
    val vk = Sp1Groth16.VerifyingKey
    expect((vk.alpha +: vk.ic).forall(Bn254.onCurveG1))
      .and(expect(List(vk.beta, vk.gamma, vk.delta).forall(q => Bn254.onCurveG2(q) && Bn254.inSubgroupG2(q))))
      .and(expect.same(5, vk.publicInputs))
  }

  envTest("real SP1 proofs verify (premium JsonLogic program, shielded transfer)") {
    case Env(engine, premium, shielded) =>
      List(premium, shielded).foldMap(f => expect.same(Right(()), Sp1Groth16.verify(engine)(f.vkey, f.publicValues, f.proofBytes)))
  }

  envTest("tampering with the proof, public values, framing or program key is rejected with its exact refusal") {
    case Env(engine, premium, shielded) =>
      val f = premium
      def frameWord(i: Int, v: BigInt) = f.proofBytes.patch(4L + 32L * i, Bn254.be32(v))
      expect
        .same(
          Left(Groth16Error.InvalidProof(Groth16Error.InvalidReason.Curve(ZkError.InvalidPoint(offCurveInPairing)))),
          Sp1Groth16.verify(engine)(f.vkey, f.publicValues, flip(f.proofBytes, f.proofBytes.size - 1))
        )
        .and(expect.same(Left(Groth16Error.PairingCheckFailed), Sp1Groth16.verify(engine)(f.vkey, flip(f.publicValues, 0), f.proofBytes)))
        .and(
          expect
            .same(
              Left(Groth16Error.Rejected(Groth16Error.Framing.Selector)),
              Sp1Groth16.verify(engine)(f.vkey, f.publicValues, flip(f.proofBytes, 0))
            )
        )
        .and(
          expect.same(
            Left(Groth16Error.Rejected(Groth16Error.Framing.ExitCode)),
            Sp1Groth16.verify(engine)(f.vkey, f.publicValues, frameWord(0, 1))
          )
        )
        .and(
          expect.same(
            Left(Groth16Error.Rejected(Groth16Error.Framing.VkRoot)),
            Sp1Groth16.verify(engine)(f.vkey, f.publicValues, frameWord(1, Sp1Groth16.VkRoot + 1))
          )
        )
        .and(
          expect.same(
            Left(Groth16Error.Malformed(Groth16Error.MalformedReason.Width(Groth16Error.Subject.ProgramVKey, 32, 31))),
            Sp1Groth16.verify(engine)(f.vkey.drop(1), f.publicValues, f.proofBytes)
          )
        )
        .and(
          expect.same(
            Left(Groth16Error.InvalidProof(Groth16Error.InvalidReason.InputNotInField(0))),
            Sp1Groth16.verify(engine)(ByteVector.high(32), f.publicValues, f.proofBytes)
          )
        )
        .and(expect.same(Left(Groth16Error.PairingCheckFailed), Sp1Groth16.verify(engine)(flip(f.vkey, 31), f.publicValues, f.proofBytes)))
        .and(
          expect.same(Left(Groth16Error.PairingCheckFailed), Sp1Groth16.verify(engine)(shielded.vkey, shielded.publicValues, f.proofBytes))
        )
  }

  envTest("adversarial points: off-curve A and non-subgroup B are invalid proofs; a coordinate >= P is malformed") {
    case Env(engine, premium, _) =>
      val f = premium
      val offCurve = setWord(f.proofBytes, 1, (word(f.proofBytes, 1) + 1).mod(Bn254.P))
      // on the twist, outside the order-r subgroup (x = 2 + i)
      val nonSub = List(
        2 -> BigInt(1),
        3 -> BigInt(2),
        4 -> BigInt("19659275751359636165940301690575149581329631496732780143538578556285923319774"),
        5 -> BigInt("7292567877523311580221095596750716176434782432868683424513645834767876293070")
      ).foldLeft(f.proofBytes) { case (b, (i, v)) => setWord(b, i, v) }
      val planted = Bn254.G2(
        Bn254.Fp2(2, 1),
        Bn254.Fp2(
          BigInt("7292567877523311580221095596750716176434782432868683424513645834767876293070"),
          BigInt("19659275751359636165940301690575149581329631496732780143538578556285923319774")
        )
      )
      val nonCanonical = setWord(f.proofBytes, 0, Bn254.P)
      val identityA = setWord(setWord(f.proofBytes, 0, 0), 1, 0)
      expect
        .same(
          Left(Groth16Error.InvalidProof(Groth16Error.InvalidReason.Curve(ZkError.InvalidPoint(offCurveInPairing)))),
          Sp1Groth16.verify(engine)(f.vkey, f.publicValues, offCurve)
        )
        .and(expect(Bn254.onCurveG2(planted) && !Bn254.inSubgroupG2(planted), "the planted point isolates the subgroup check"))
        .and(expect.same(Left(ZkError.InvalidPoint(ZkError.PointReason.NotInSubgroup)), Bn254.G2.from(planted.x, planted.y)))
        .and(expect.same(Left(ZkError.InvalidPoint(ZkError.PointReason.NotOnCurve(ZkError.Group.G1))), Bn254.G1.from(1, 3)))
        .and(expect.same(Left(ZkError.Malformed(ZkError.MalformedReason.NonCanonical(ZkError.Coordinate.G1X))), Bn254.G1.from(Bn254.P, 2)))
        .and(
          expect.same(
            Left(Groth16Error.InvalidProof(Groth16Error.InvalidReason.Curve(ZkError.InvalidPoint(ZkError.PointReason.NotInSubgroup)))),
            Sp1Groth16.verify(engine)(f.vkey, f.publicValues, nonSub)
          )
        )
        .and(
          expect.same(
            Left(Groth16Error.Malformed(Groth16Error.MalformedReason.NonCanonical(Groth16Error.ProofCoordinate.AX))),
            Sp1Groth16.verify(engine)(f.vkey, f.publicValues, nonCanonical)
          )
        )
        .and(
          expect.same(
            Left(Groth16Error.InvalidProof(Groth16Error.InvalidReason.Identity(Groth16Error.ProofPoint.A))),
            Sp1Groth16.verify(engine)(f.vkey, f.publicValues, identityA)
          )
        )
        .and(
          expect.same(
            Left(Groth16Error.Malformed(Groth16Error.MalformedReason.Width(Groth16Error.Subject.Sp1ProofBytes, 356, 355))),
            Sp1Groth16.verify(engine)(f.vkey, f.publicValues, f.proofBytes.dropRight(1))
          )
        )
  }

  pureTest("pairing algebra: e(G1, G2) e(-G1, G2) = 1, bilinearity, and e(G1, G2) alone is not 1") {
    val g1 = Some(Bn254.G1(1, 2))
    val g2 = Some(Sp1Groth16.VerifyingKey.gamma) // any point of the order-r subgroup
    val (a, b) = (BigInt(123456789), BigInt(987654321))
    expect(Bn254.pairingProductIsOne(List(g1 -> g2, Bn254.negG1(g1) -> g2)))
      .and(expect(Bn254.pairingProductIsOne(List(Bn254.mulG1(g1, a) -> Bn254.mulG2(g2, b), Bn254.negG1(Bn254.mulG1(g1, a * b)) -> g2))))
      .and(expect(!Bn254.pairingProductIsOne(List(g1 -> g2))))
  }
}

object Sp1Groth16Checks {
  final case class Fixture(vkey: ByteVector, publicValues: ByteVector, proofBytes: ByteVector)

  /** The engine under test and the two real proofs. */
  final case class Env(engine: Bn254Engine, premium: Fixture, shielded: Fixture)
}

object Sp1Groth16Suite extends Sp1Groth16Checks {
  def engine: Resource[IO, Bn254Engine] = Resource.pure(Bn254Engine.reference)
  def offCurveInPairing: ZkError.PointReason = ZkError.PointReason.NotOnCurve(ZkError.Group.G1)
}

object Sp1Groth16GnarkSuite extends Sp1Groth16Checks {
  def engine: Resource[IO, Bn254Engine] = Resource.eval(Bn254Engine.gnark[IO])
  def offCurveInPairing: ZkError.PointReason = ZkError.PointReason.GnarkNotOnCurve
}
