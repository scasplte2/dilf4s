package xyz.kd5ujc.crypto.zk

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Paths}

import cats.Show
import cats.effect.{IO, Resource}
import cats.syntax.all._

import io.circe.parser
import org.scalacheck.Gen
import scodec.bits.ByteVector
import weaver.IOSuite
import weaver.scalacheck.Checkers

/** go-ethereum's EIP-196/197 precompile vectors (core/vm/testdata/precompiles). */
object Bn254Suite extends IOSuite with Checkers {

  private def vectors(name: String): List[(String, ByteVector, ByteVector)] =
    parser
      .parse(new String(Files.readAllBytes(Paths.get("docs", "test-vectors", "zk", s"$name.json")), UTF_8))
      .flatMap(_.as[List[Map[String, io.circe.Json]]])
      .toOption
      .get
      .map(m =>
        (m("Name").asString.get, ByteVector.fromValidHex(m("Input").asString.get), ByteVector.fromValidHex(m("Expected").asString.get))
      )

  /** The gnark engine is loaded once for the suite, as an effect, rather than while the suite object initialises. */
  type Res = Bn254Engine
  def sharedResource: Resource[IO, Bn254Engine] = Resource.eval(Bn254Engine.gnark[IO])

  private def replay(name: String, count: Int, on: String = "the precompile functions")(
    f: Bn254Engine => ByteVector => Either[ZkError, ByteVector]
  ) =
    test(s"$name: go-ethereum vectors, on $on") { gnark =>
      IO {
        val vs = vectors(name)
        expect.same(count, vs.size).and(vs.foldMap { case (n, in, out) => expect.same(Right(out), f(gnark)(in)).and(expect(true, n)) })
      }
    }

  private def word(ok: Boolean): ByteVector = ByteVector.low(31) :+ (if (ok) 1 else 0).toByte

  replay("bn256Add", 16)(_ => Bn254.ecAdd)
  replay("bn256ScalarMul", 19)(_ => Bn254.ecMul)
  replay("bn256Pairing", 14)(_ => in => Bn254.ecPairing(in).map(word))

  // ---- the engines: both replay the same vectors (with the precompiles' zero-padding applied here), and agree

  private def engine(label: String)(engineOf: Bn254Engine => Bn254Engine): Unit = {
    replay("bn256Add", 16, label) { gnark => in =>
      val x = in.take(128).padRight(128)
      engineOf(gnark).add(x.take(64), x.drop(64))
    }
    replay("bn256ScalarMul", 19, label) { gnark => in =>
      val x = in.take(96).padRight(96)
      engineOf(gnark).mul(x.take(64), x.drop(64))
    }
    replay("bn256Pairing", 14, label) { gnark => in =>
      if (in.size % 192 != 0) Left(ZkError.Malformed(ZkError.MalformedReason.PairingInputWidth(in.size)))
      else engineOf(gnark).pairing(in.grouped(192).map(c => c.take(64) -> c.drop(64)).toVector).map(word)
    }
  }

  engine("the reference engine")(_ => Bn254Engine.reference)
  engine("gnark")(identity)

  private val g1 =
    Bn254.encodeG1(Bn254.decodeG1(ByteVector.low(31) ++ ByteVector(1) ++ ByteVector.low(31) ++ ByteVector(2)).toOption.flatten)
  private val scalar: Gen[ByteVector] = Gen.listOfN(32, Gen.choose(Byte.MinValue, Byte.MaxValue)).map(ByteVector(_))
  private given Show[(ByteVector, ByteVector)] = Show.show { case (a, b) => s"${a.toHex}/${b.toHex}" }

  pureTest("the shared BN254 group order is EIP-197's r, and r·G is the identity while (r - 1)·G is -G") {
    val generator = Bn254.decodeG1(ByteVector.low(31) ++ ByteVector(1) ++ ByteVector.low(31) ++ ByteVector(2)).toOption.flatten
    expect
      .same(BigInt("21888242871839275222246405745257275088548364400416034343698204186575808495617"), Bn254.R)
      .and(expect.same(xyz.kd5ujc.core.hash.Fr.Modulus, Bn254.R))
      .and(expect(generator.isDefined, "the generator decodes"))
      .and(expect.same(None, Bn254.mulG1(generator, Bn254.R)))
      .and(expect.same(Bn254.negG1(generator), Bn254.mulG1(generator, Bn254.R - 1)))
  }

  test("one fault: both engines give the same exact refusal, except what gnark leaves unnamed (a coordinate, a pairing's curve)") { gnark =>
    IO {
      import ZkError.{Coordinate, Encoding, Group, MalformedReason, PointReason}
      def word(x: BigInt) = Bn254.be32(x)
      val g2 = Bn254.encodeG2(Some(Sp1Groth16.VerifyingKey.gamma))
      val offCurve = word(1) ++ word(3)
      val nonCanonical = word(Bn254.P) ++ word(2)
      val offTwist = g2.update(127, (g2(127) ^ 1).toByte)
      val nonSubgroup = word(1) ++ word(2) ++
        word(BigInt("19659275751359636165940301690575149581329631496732780143538578556285923319774")) ++
        word(BigInt("7292567877523311580221095596750716176434782432868683424513645834767876293070"))
      def refusals[A](f: Bn254Engine => Either[ZkError, A])(reference: ZkError, native: ZkError) =
        expect.same(Left(reference), f(Bn254Engine.reference)).and(expect.same(Left(native), f(gnark)))
      def same[A](f:   Bn254Engine => Either[ZkError, A])(e: ZkError) = refusals(f)(e, e)
      def malformed(r: MalformedReason): ZkError = ZkError.Malformed(r)
      def invalid(r:   PointReason): ZkError = ZkError.InvalidPoint(r)
      same(_.add(g1.drop(1), g1))(malformed(MalformedReason.Width(Encoding.G1Point, 64, 63)))
        .and(same(_.mul(g1, word(2).drop(1)))(malformed(MalformedReason.Width(Encoding.Scalar, 32, 31))))
        .and(same(_.pairing(Vector(g1 -> g2.drop(1))))(malformed(MalformedReason.Width(Encoding.G2Point, 128, 127))))
        .and(same(_.add(g1, offCurve))(invalid(PointReason.NotOnCurve(Group.G1))))
        .and(same(_.mul(offCurve, word(2)))(invalid(PointReason.NotOnCurve(Group.G1))))
        .and(same(_.pairing(Vector(g1 -> nonSubgroup)))(invalid(PointReason.NotInSubgroup)))
        .and(
          refusals(_.add(nonCanonical, g1))(
            malformed(MalformedReason.NonCanonical(Coordinate.G1X)),
            malformed(MalformedReason.GnarkNonCanonical)
          )
        )
        .and(
          refusals(_.pairing(Vector(g1 -> (word(Bn254.P) ++ g2.drop(32)))))(
            malformed(MalformedReason.NonCanonical(Coordinate.G2XImag)),
            malformed(MalformedReason.GnarkNonCanonical)
          )
        )
        .and(refusals(_.pairing(Vector(offCurve -> g2)))(invalid(PointReason.NotOnCurve(Group.G1)), invalid(PointReason.GnarkNotOnCurve)))
        .and(refusals(_.pairing(Vector(g1 -> offTwist)))(invalid(PointReason.NotOnCurve(Group.G2)), invalid(PointReason.GnarkNotOnCurve)))
        // two faults: the reference decodes each argument in turn, gnark checks every width before it reads a point
        .and(
          refusals(_.add(offCurve, g1.drop(1)))(
            invalid(PointReason.NotOnCurve(Group.G1)),
            malformed(MalformedReason.Width(Encoding.G1Point, 64, 63))
          )
        )
        .and(
          refusals(_.pairing(Vector(offCurve -> g2, g1 -> g2.drop(1))))(
            invalid(PointReason.NotOnCurve(Group.G1)),
            malformed(MalformedReason.Width(Encoding.G2Point, 128, 127))
          )
        )
    }
  }

  test("gnark agrees with the reference on k·G and on sums of multiples, for random 256-bit scalars") { gnark =>
    forall(Gen.zip(scalar, scalar)) {
      case (j, k) =>
        val both = List(Bn254Engine.reference, gnark).map { e =>
          (e.mul(g1, j), e.mul(g1, k)).tupled.flatMap { case (p, q) => e.add(p, q).map((p, q, _)) }
        }
        expect.same(both.head, both(1)).and(expect(both.head.isRight, "valid points"))
    }
  }
}
