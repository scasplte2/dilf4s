package xyz.kd5ujc.jlvm

import cats.Show
import cats.effect.{IO, Resource}
import cats.syntax.all._

import xyz.kd5ujc.core.canonical.CanonicalValue._
import xyz.kd5ujc.core.canonical.{CanonicalValue, ValueKind}
import xyz.kd5ujc.core.hash.{Fr, Poseidon => PoseidonHash}
import xyz.kd5ujc.crypto.zk.{Bn254, Groth16Error, ZkError}
import xyz.kd5ujc.jlvm.JlvmError._
import xyz.kd5ujc.test.unexpected

import io.circe.Json
import org.hyperledger.besu.nativelib.gnark.LibGnarkEIP196
import org.scalacheck.Gen
import scodec.bits.{ByteVector, hex}
import weaver.scalacheck.{CheckConfig, Checkers}
import weaver.{Expectations, IOSuite}

/**
 * The zk operations on one BN254 engine: the suite runs once on the pure-Scala reference and once on gnark. The engine is
 * the suite's shared resource, so nothing is loaded while the suite object initialises.
 */
abstract class ZkOpsChecks extends IOSuite with Checkers {

  type Res = ZkOps

  /** How the engine refuses a G1 coordinate equal to p: the reference names the coordinate, gnark does not. */
  def nonCanonicalG1X: ZkError.MalformedReason

  /** How the engine refuses a pairing's G1 point off the curve: the reference names the group, gnark does not. */
  def offCurveInPairing: ZkError.PointReason

  /** A test on the operations, run inside IO so a failure stays in the test. */
  private def zkTest(name: String)(body: ZkOps ?=> Expectations): Unit = test(name)(zk => IO(body(using zk)))

  override def checkConfig: CheckConfig = CheckConfig.default.withMinimumSuccessful(40)

  private given Show[Op] = Show.show(_.wire)
  private given Show[CanonicalValue] = Show.fromToString

  private val zkOps: Set[Op] =
    Set(Op.Poseidon, Op.PmtVerify, Op.Groth16Verify, Op.EcvrfVerify, Op.Bn254Add, Op.Bn254Mul, Op.Bn254Pairing)

  private def run(op: Op, args: CanonicalValue*)(using zk: ZkOps): Either[JlvmError, CanonicalValue] =
    zk(op, args.toVector).getOrElse(unexpected(op, "a zero-knowledge operation"))

  private def a(vs: CanonicalValue*): CanonicalValue = JlvmFixtureFailure.value(CanonicalValue.array(vs.toVector))
  private def b(h:  ByteVector): CanonicalValue = CBytes(h)

  /** The outcome's category: `value`, or the error's kind. */
  private def kind(r: Either[JlvmError, CanonicalValue]): Option[JlvmErrorKind] = r.left.toOption.map(_.kind)

  // ---- metakit conformance vectors (lang/scala/jlvm/src/test/resources/vectors/jlvm_zk_from_metakit.json)

  import MetakitZkCases.{Case, Provenance}

  private def surface(j: Json): CanonicalValue = JlvmFixtureFailure.value(JsonSurface.parse(j.noSpaces))

  /** How a metakit error row is pinned: the whole refusal, or, where its cause is another family's, op, role and cause kind. */
  private enum Pinned {
    case Exact(error: JlvmError)
    case ForeignCause(op: Op, role: Role, cause: CryptoCauseKind)
  }

  /** Every error row, by its index in the file, with the refusal it must give on this engine. */
  private def errorRows: Map[Int, Pinned] = {
    import Pinned.{Exact, ForeignCause}
    def width(op: Op, role: Role, expected: Long, actual: Long) = Exact(
      JlvmError.Crypto(op, CryptoReason.ByteWidth(role, expected, actual))
    )
    def text(op: Op, role: Role) = Exact(JlvmError.Type(op, TypeReason.Expected(Vector(ValueKind.Bytes), ValueKind.Text, role)))
    def zk(op:   Op, role: Role)(e: ZkError) = Exact(JlvmError.Crypto(op, CryptoReason.Refused(CryptoCause.Zk(e), role)))
    val g1OffCurve = ZkError.InvalidPoint(ZkError.PointReason.NotOnCurve(ZkError.Group.G1))
    Map(
      4  -> Exact(JlvmError.Arity(Op.Poseidon, ArgumentCount.Between(1, PoseidonHash.MaxInputs), 5)),
      5  -> ForeignCause(Op.Poseidon, Role.Input(0), CryptoCauseKind.Poseidon),
      6  -> ForeignCause(Op.Poseidon, Role.Input(0), CryptoCauseKind.Poseidon),
      7  -> width(Op.Poseidon, Role.Input(0), 32, 4),
      8  -> width(Op.Poseidon, Role.Input(0), 32, 0),
      9  -> text(Op.Poseidon, Role.Input(0)),
      10 -> text(Op.Poseidon, Role.Input(0)),
      11 -> Exact(JlvmError.Arity(Op.Poseidon, ArgumentCount.Between(1, PoseidonHash.MaxInputs), 0)),
      16 -> ForeignCause(Op.PmtVerify, Role.Index, CryptoCauseKind.PoseidonMerkle),
      18 -> ForeignCause(Op.PmtVerify, Role.Leaf, CryptoCauseKind.Poseidon),
      19 -> text(Op.PmtVerify, Role.Leaf),
      24 -> zk(Op.Bn254Add, Role.Sum)(g1OffCurve),
      25 -> width(Op.Bn254Add, Role.A, 64, 2),
      29 -> zk(Op.Bn254Mul, Role.Point)(g1OffCurve),
      30 -> width(Op.Bn254Mul, Role.Point, 64, 2),
      31 -> width(Op.Bn254Mul, Role.Scalar, 32, 2),
      35 -> width(Op.Bn254Pairing, Role.PairG2(0), 128, 2),
      36 -> zk(Op.Bn254Pairing, Role.Pairing)(ZkError.InvalidPoint(offCurveInPairing)),
      37 -> zk(Op.Bn254Pairing, Role.Pairing)(ZkError.InvalidPoint(ZkError.PointReason.NotInSubgroup)),
      41 -> text(Op.EcvrfVerify, Role.PublicKey),
      42 -> width(Op.EcvrfVerify, Role.Proof, 80, 79),
      49 -> width(Op.Groth16Verify, Role.Vkey, 32, 31),
      50 -> width(Op.Groth16Verify, Role.Vkey, 32, 33),
      53 -> Exact(
        JlvmError.Crypto(
          Op.Groth16Verify,
          CryptoReason.Refused(
            CryptoCause.Groth16(Groth16Error.Malformed(Groth16Error.MalformedReason.NonCanonical(Groth16Error.ProofCoordinate.AX)))
          )
        )
      )
    )
  }

  private def check(index: Int, c: Case)(using zk: ZkOps) = {
    val clue = s"${c.category} ${c.op.wire} ${c.note.getOrElse("")}"
    val result = zk(c.op, c.args.map(surface))
    (c.expected, c.error, errorRows.get(index)) match {
      case (Some(e), None, None) => expect(result == Some(Right(surface(e))), s"$clue: expected ${e.noSpaces}, got $result")
      case (None, Some(k), Some(Pinned.Exact(error))) =>
        expect.same(Some(Left(error)), result).and(expect.same(k, error.kind))
      case (None, Some(k), Some(Pinned.ForeignCause(op, role, cause))) =>
        result match {
          case Some(Left(e @ JlvmError.Crypto(`op`, CryptoReason.Refused(actual, `role`)))) =>
            expect.same(cause, actual.kind).and(expect.same(k, e.kind))
          case other => failure(s"$clue: expected a ${cause.wire} cause at ${role.message}, got $other")
        }
      case other => failure(s"$clue: a vector needs exactly one of expected and error, and an error row its pinned refusal: $other")
    }
  }

  test("metakit zk conformance vectors: every value and every refusal is reproduced") { zk =>
    given ZkOps = zk
    MetakitZkCases.cases.map { cs =>
      cs.zipWithIndex.map { case (c, i) => check(i, c) }
        .foldLeft(expect.same(54, cs.size))(_ and _)
        .and(expect.same(errorRows.keySet, cs.zipWithIndex.collect { case (c, i) if c.error.isDefined => i }.toSet))
        .and(expect.same(40, cs.count(_.status == Provenance.Ported)))
        .and(expect.same(14, cs.count(_.status == Provenance.Adapted)))
        .and(expect.same(zkOps, cs.map(_.op).toSet))
    }
  }

  // ---- dispatch and totality

  test("ZkOps implements exactly the seven zk ops and returns None for every other op") { zk =>
    IO(
      Op.values.toList.map(op => expect.same(zkOps(op), zk(op, Vector.empty).isDefined)).foldLeft(success)(_ and _)
    )
  }

  private val rawBytes: Gen[CanonicalValue] =
    Gen
      .oneOf(0, 1, 31, 32, 33, 64, 80, 128, 192, 356)
      .flatMap(n => Gen.listOfN(n, Gen.choose(Byte.MinValue, Byte.MaxValue)))
      .map(bs => CBytes(ByteVector(bs)))

  private val scalar: Gen[CanonicalValue] =
    Gen.oneOf(rawBytes, Gen.choose(-3L, 300L).map(n => CInt(n)), Gen.const(CNull), Gen.const(True))

  private val argument: Gen[CanonicalValue] =
    Gen.oneOf(
      scalar,
      Gen.choose(0, 3).flatMap(Gen.listOfN(_, scalar)).map(xs => a(xs*)),
      Gen.choose(0, 2).flatMap(Gen.listOfN(_, Gen.listOfN(2, rawBytes).map(xs => a(xs*)))).map(xs => a(xs*))
    )

  test("every zk op is total on random exact-width bytes, integers and nested arrays: a value or a typed error") { zk =>
    val args = Gen.choose(0, 4).flatMap(Gen.listOfN(_, argument)).map(_.toVector)
    forall(Gen.zip(Gen.oneOf(zkOps.toList), args)) {
      case (op, vs) =>
        val r = zk(op, vs)
        expect(r.isDefined, s"${op.wire} must be implemented")
          .and(
            expect(
              r.map(kind).forall(Set(None, Some(JlvmErrorKind.Type), Some(JlvmErrorKind.Arity), Some(JlvmErrorKind.Crypto))),
              s"unexpected outcome: $r"
            )
          )
    }
  }

  // ---- shapes

  private val one = b(hex"0000000000000000000000000000000000000000000000000000000000000001")
  private val two = b(hex"0000000000000000000000000000000000000000000000000000000000000002")

  /** r - 1, so `bn254_mul(P, minusOne)` is `-P`. */
  private val minusOne = b(hex"30644e72e131a029b85045b68181585d2833e84879b9709143e1f593f0000000")

  private val g1Gen = b(ByteVector.fromLong(1L).padLeft(32) ++ ByteVector.fromLong(2L).padLeft(32))
  private val g2Gen = b(
    hex"198e9393920d483a7260bfb731fb5d25f1aa493335a9e71297e485b7aef312c21800deef121f1e76426a00665e5c4479674322d4f75edadd46debd5cd992f6ed090689d0585ff075ec9e99ad690c3395bc4b313370b38ef355acdadcd122975b12c85ea5db8c6deb4aab71808dcb408fe3d1e7690c43d37b4ce6cc0166fa7daa"
  )
  private val infinity = b(ByteVector.low(64))

  zkTest("poseidon takes its elements as arguments or as one array, and returns 32 bytes") {
    val variadic = run(Op.Poseidon, one, two)
    expect
      .same(variadic, run(Op.Poseidon, a(one, two)))
      .and(expect.same(Right(b(hex"115cc0f5e7d690413df64c6b9662e9cf2a3617f2743245519e19607a4417189a")), variadic))
      .and(expect.same(Some(JlvmErrorKind.Arity), kind(run(Op.Poseidon, a(one, one, one, one, one)))))
      .and(expect.same(Some(JlvmErrorKind.Arity), kind(run(Op.Poseidon, a()))))
      .and(expect.same(Some(JlvmErrorKind.Type), kind(run(Op.Poseidon, CInt(1)))))
  }

  zkTest("bn254_pairing takes pairs as arguments or one array of pairs; e(P, Q) * e(-P, Q) is the identity") {
    val neg = JlvmFixtureFailure.value(run(Op.Bn254Mul, g1Gen, minusOne))
    expect
      .same(Right(True), run(Op.Bn254Pairing, a(g1Gen, g2Gen), a(neg, g2Gen)))
      .and(expect.same(Right(True), run(Op.Bn254Pairing, a(a(g1Gen, g2Gen), a(neg, g2Gen)))))
      .and(expect.same(Right(False), run(Op.Bn254Pairing, a(g1Gen, g2Gen))))
      .and(expect.same(Right(True), run(Op.Bn254Pairing)))
      .and(expect.same(Right(True), run(Op.Bn254Pairing, a(infinity, g2Gen))))
      .and(expect.same(Left(JlvmError.Crypto(Op.Bn254Pairing, CryptoReason.PairWidth(0, 1))), run(Op.Bn254Pairing, a(g1Gen))))
      .and(
        expect.same(
          Left(JlvmError.Type(Op.Bn254Pairing, TypeReason.Expected(Vector(ValueKind.Array), ValueKind.Bytes, Role.Pair(0)))),
          run(Op.Bn254Pairing, g1Gen)
        )
      )
      .and(
        expect.same(
          Left(JlvmError.Crypto(Op.Bn254Pairing, CryptoReason.PairCount(ZkOps.MaxPairs, ZkOps.MaxPairs + 1))),
          run(Op.Bn254Pairing, a(Vector.fill(ZkOps.MaxPairs + 1)(a(infinity, g2Gen))*))
        )
      )
  }

  zkTest("bn254_add and bn254_mul agree: P + P = 2P, P + (-P) = O, 0P = O, and any 256-bit scalar is accepted") {
    expect
      .same(run(Op.Bn254Mul, g1Gen, two), run(Op.Bn254Add, g1Gen, g1Gen))
      .and(expect.same(Right(infinity), run(Op.Bn254Mul, g1Gen, minusOne).flatMap(n => run(Op.Bn254Add, g1Gen, n))))
      .and(expect.same(Right(infinity), run(Op.Bn254Mul, g1Gen, b(ByteVector.low(32)))))
      .and(expect.same(Right(g1Gen), run(Op.Bn254Add, infinity, g1Gen)))
      .and(expect(run(Op.Bn254Mul, g1Gen, b(ByteVector.high(32))).isRight, "mul takes any 256-bit scalar"))
      .and(expect.same(Left(JlvmError.Arity(Op.Bn254Add, ArgumentCount.Exactly(2), 1)), run(Op.Bn254Add, g1Gen)))
      .and(
        expect.same(
          Left(JlvmError.Type(Op.Bn254Mul, TypeReason.Expected(Vector(ValueKind.Bytes), ValueKind.Int, Role.Scalar))),
          run(Op.Bn254Mul, g1Gen, CInt(2))
        )
      )
  }

  private def pmtRefusal(role: Role, e: xyz.kd5ujc.accumulators.poseidon.PoseidonMerkleError): Either[JlvmError, CanonicalValue] =
    Left(JlvmError.Crypto(Op.PmtVerify, CryptoReason.Refused(CryptoCause.PoseidonMerkle(e), role)))

  zkTest("pmt_verify binds the verifier's depth: a path of another length is refused, so no inner node is a leaf") {
    import xyz.kd5ujc.accumulators.poseidon.PoseidonMerkleError.{Depth, DepthMismatch}
    val zero = CInt(0)
    val notASibling = JlvmFixtureFailure.value(CanonicalValue.text("not a field element"))
    // root = compress(leaf, sib): a depth-1 tree, which a depth-2 verifier must not accept, nor the root as a leaf
    val (leafF, sibF) = (Fr.from(BigInt(1)).toOption.get, Fr.from(BigInt(2)).toOption.get)
    val rootV = b(Bn254.be32(PoseidonHash.compress(leafF, sibF).value))
    expect
      .same(Right(True), run(Op.PmtVerify, rootV, one, zero, a(two), CInt(1)))
      .and(expect.same(Right(False), run(Op.PmtVerify, rootV, two, zero, a(two), CInt(1))))
      .and(expect.same(pmtRefusal(Role.Siblings, DepthMismatch(2L, 1L)), run(Op.PmtVerify, rootV, one, zero, a(two), CInt(2))))
      .and(expect.same(pmtRefusal(Role.Siblings, DepthMismatch(1L, 0L)), run(Op.PmtVerify, rootV, rootV, zero, a(), CInt(1))))
      .and(expect.same(pmtRefusal(Role.Siblings, DepthMismatch(1L, 2L)), run(Op.PmtVerify, rootV, one, zero, a(two, two), CInt(1))))
      // the depth's range comes before the path's length, which comes before any sibling is read
      .and(List((0L, false, 0L), (-1L, true, 1L), (-256L, true, 9L), (ZkOps.MaxSiblings + 1L, false, 9L)).foldMap {
        case (d, negative, bits) =>
          expect.same(pmtRefusal(Role.Depth, Depth(negative, bits)), run(Op.PmtVerify, rootV, one, zero, a(notASibling), CInt(d)))
      })
      .and(
        expect.same(
          pmtRefusal(Role.Depth, Depth(false, 101L)),
          // a depth beyond 64 bits is named by its bit length, never by its value
          run(Op.PmtVerify, rootV, one, zero, a(), xyz.kd5ujc.core.canonical.CanonicalGens.int(BigInt(1) << 100))
        )
      )
      .and(
        expect.same(
          pmtRefusal(Role.Depth, Depth(true, 101L)),
          run(Op.PmtVerify, rootV, one, zero, a(), xyz.kd5ujc.core.canonical.CanonicalGens.int(-(BigInt(1) << 100)))
        )
      )
      .and(expect.same(pmtRefusal(Role.Siblings, DepthMismatch(2L, 1L)), run(Op.PmtVerify, rootV, one, zero, a(notASibling), CInt(2))))
      .and(
        expect.same(
          Left(JlvmError.Type(Op.PmtVerify, TypeReason.Expected(Vector(ValueKind.Int), ValueKind.Bytes, Role.Depth))),
          run(Op.PmtVerify, rootV, one, zero, a(two), one)
        )
      )
      .and(expect.same(Some(JlvmErrorKind.Crypto), kind(run(Op.PmtVerify, one, one, CInt(-1), a(two), CInt(1)))))
      .and(expect.same(Some(JlvmErrorKind.Crypto), kind(run(Op.PmtVerify, one, one, CInt(2), a(two), CInt(1)))))
      .and(expect.same(Some(JlvmErrorKind.Type), kind(run(Op.PmtVerify, one, one, one, a(two), CInt(1)))))
      .and(expect.same(Some(JlvmErrorKind.Type), kind(run(Op.PmtVerify, one, one, zero, one, CInt(1)))))
      .and(expect.same(Left(JlvmError.Arity(Op.PmtVerify, ArgumentCount.Exactly(5), 4)), run(Op.PmtVerify, one, one, zero, a())))
  }

  zkTest("pmt_verify: the index's range is checked against the depth before any sibling is read") {
    import xyz.kd5ujc.accumulators.poseidon.PoseidonMerkleError.Position
    import xyz.kd5ujc.core.hash.PoseidonError.NonCanonical
    val notASibling = JlvmFixtureFailure.value(CanonicalValue.text("not a field element"))
    val notBelowR = b(Bn254.be32(Fr.Modulus))
    val notBelowRCause = JlvmError.Crypto(
      Op.PmtVerify,
      CryptoReason.Refused(CryptoCause.Poseidon(NonCanonical(false, Fr.Modulus.bitLength.toLong)), Role.Sibling(0))
    )
    val notBytes = JlvmError.Type(Op.PmtVerify, TypeReason.Expected(Vector(ValueKind.Bytes), ValueKind.Text, Role.Sibling(0)))
    expect
      .same(pmtRefusal(Role.Index, Position(false, 3L, 2L)), run(Op.PmtVerify, one, one, CInt(4), a(notBelowR, two), CInt(2)))
      .and(expect.same(pmtRefusal(Role.Index, Position(false, 3L, 2L)), run(Op.PmtVerify, one, one, CInt(4), a(notASibling, two), CInt(2))))
      .and(expect.same(pmtRefusal(Role.Index, Position(true, 1L, 2L)), run(Op.PmtVerify, one, one, CInt(-1), a(notBelowR, two), CInt(2))))
      .and(expect.same(pmtRefusal(Role.Index, Position(true, 1L, 2L)), run(Op.PmtVerify, one, one, CInt(-1), a(notASibling, two), CInt(2))))
      .and(expect.same(pmtRefusal(Role.Index, Position(true, 3L, 2L)), run(Op.PmtVerify, one, one, CInt(-4), a(notASibling, two), CInt(2))))
      // within [0, 2^depth) the index passes, and the sibling is refused by its own fault
      .and(expect.same(Left(notBelowRCause), run(Op.PmtVerify, one, one, CInt(3), a(notBelowR, two), CInt(2))))
      .and(expect.same(Left(notBytes), run(Op.PmtVerify, one, one, CInt(0), a(notASibling, two), CInt(2))))
  }

  zkTest("pmt_verify: an index of any size is refused without rendering it") {
    val huge = xyz.kd5ujc.core.canonical.CanonicalGens.int((BigInt(1) << CanonicalValue.MaxIntegerBits) - 1)
    expect.same(
      // the cause names the index by its bit length, never its digits
      pmtRefusal(
        Role.Index,
        xyz.kd5ujc.accumulators.poseidon.PoseidonMerkleError.Position(false, CanonicalValue.MaxIntegerBits.toLong, 1L)
      ),
      run(Op.PmtVerify, one, one, huge, a(one), CInt(1))
    )
  }

  zkTest("ecvrf_verify and groth16_verify: invalid is false, wrong widths are Crypto errors, wrong kinds Type errors") {
    val pk = b(ByteVector.low(32))
    val proof = b(ByteVector.low(80))
    val invalid = JlvmFixtureFailure.value(CanonicalValue.map(List("valid" -> False)))
    expect
      .same(Right(invalid), run(Op.EcvrfVerify, pk, b(ByteVector.empty), proof))
      .and(
        expect.same(
          Left(JlvmError.Crypto(Op.EcvrfVerify, CryptoReason.ByteWidth(Role.Proof, 80, 79))),
          run(Op.EcvrfVerify, pk, b(ByteVector.empty), b(ByteVector.low(79)))
        )
      )
      .and(
        expect.same(
          Left(JlvmError.Type(Op.EcvrfVerify, TypeReason.Expected(Vector(ValueKind.Bytes), ValueKind.Int, Role.Alpha))),
          run(Op.EcvrfVerify, pk, CInt(1), proof)
        )
      )
      .and(expect.same(Left(JlvmError.Arity(Op.EcvrfVerify, ArgumentCount.Exactly(3), 2)), run(Op.EcvrfVerify, pk, proof)))
      .and(
        expect.same(
          Left(
            JlvmError.Crypto(
              Op.Groth16Verify,
              CryptoReason.Refused(
                CryptoCause.Groth16(
                  Groth16Error.Malformed(Groth16Error.MalformedReason.Width(Groth16Error.Subject.Sp1ProofBytes, 356, 355))
                )
              )
            )
          ),
          run(Op.Groth16Verify, b(ByteVector.low(32)), b(ByteVector.empty), b(ByteVector.low(355)))
        )
      )
      .and(expect.same(Right(False), run(Op.Groth16Verify, b(ByteVector.low(32)), b(ByteVector.empty), b(ByteVector.low(356)))))
  }

  zkTest("ecvrf_verify: a key of the wrong width is a Crypto error naming the key's role and exact widths") {
    val proof = b(ByteVector.low(80))
    val widths = List(0L, 2L, 31L, 33L, 64L)
    widths
      .map(n =>
        expect.same(
          Left(JlvmError.Crypto(Op.EcvrfVerify, CryptoReason.ByteWidth(Role.PublicKey, 32, n))),
          run(Op.EcvrfVerify, b(ByteVector.low(n)), b(ByteVector.empty), proof)
        )
      )
      .foldLeft(expect.same(5, widths.size))(_ and _)
  }

  zkTest("curve refusals retain the exact BN254 cause and the argument's role") {
    def zk(op: Op, role: Role)(e: ZkError) = Left(JlvmError.Crypto(op, CryptoReason.Refused(CryptoCause.Zk(e), role)))
    val offCurve = b(Bn254.be32(1) ++ Bn254.be32(3))
    val nonCanonical = b(Bn254.be32(Bn254.P) ++ Bn254.be32(2))
    // on the twist, outside the order-r subgroup (x = 2 + i), in EIP-197 order
    val nonSubgroup = b(
      Bn254.be32(1) ++ Bn254.be32(2) ++
      Bn254.be32(BigInt("19659275751359636165940301690575149581329631496732780143538578556285923319774")) ++
      Bn254.be32(BigInt("7292567877523311580221095596750716176434782432868683424513645834767876293070"))
    )
    val g1OffCurve = ZkError.InvalidPoint(ZkError.PointReason.NotOnCurve(ZkError.Group.G1))
    expect
      .same(zk(Op.Bn254Add, Role.Sum)(g1OffCurve), run(Op.Bn254Add, g1Gen, offCurve))
      .and(expect.same(zk(Op.Bn254Add, Role.Sum)(ZkError.Malformed(nonCanonicalG1X)), run(Op.Bn254Add, nonCanonical, g1Gen)))
      .and(expect.same(zk(Op.Bn254Mul, Role.Point)(g1OffCurve), run(Op.Bn254Mul, offCurve, two)))
      .and(
        expect.same(zk(Op.Bn254Pairing, Role.Pairing)(ZkError.InvalidPoint(offCurveInPairing)), run(Op.Bn254Pairing, a(offCurve, g2Gen)))
      )
      .and(
        expect.same(
          zk(Op.Bn254Pairing, Role.Pairing)(ZkError.InvalidPoint(ZkError.PointReason.NotInSubgroup)),
          run(Op.Bn254Pairing, a(g1Gen, nonSubgroup))
        )
      )
  }

  zkTest("poseidon output is a canonical field element: it feeds back into poseidon and pmt_verify") {
    val digest = run(Op.Poseidon, one, two)
    val expected = digest.toOption.collect { case CBytes(d) => d }
      .flatMap(d => Fr.from(BigInt(1, d.toArray)).toOption)
      .flatMap(f => PoseidonHash.hash(List(f)).toOption)
      .map(h => b(Bn254.be32(h.value)))
    expect(expected.isDefined, s"the digest decodes as a field element: $digest")
      .and(expect.same(expected, digest.flatMap(d => run(Op.Poseidon, d)).toOption))
      .and(expect.same(Right(False), digest.flatMap(d => run(Op.PmtVerify, d, d, CInt(0), a(d), CInt(1)))))
  }
}

object ZkOpsSuite extends ZkOpsChecks {
  def sharedResource: Resource[IO, ZkOps] = Resource.pure(ZkOps.reference)
  def nonCanonicalG1X: ZkError.MalformedReason = ZkError.MalformedReason.NonCanonical(ZkError.Coordinate.G1X)
  def offCurveInPairing: ZkError.PointReason = ZkError.PointReason.NotOnCurve(ZkError.Group.G1)
}

object ZkOpsGnarkSuite extends ZkOpsChecks {
  def sharedResource: Resource[IO, ZkOps] = Resource.eval(xyz.kd5ujc.crypto.zk.Bn254Engine.gnark[IO].map(new ZkOps(_)))
  // gnark's statuses, which name neither the coordinate nor the pair's point: an addition reads 128 bytes, the pairing
  // here one 192-byte pair
  def nonCanonicalG1X: ZkError.MalformedReason =
    ZkError.MalformedReason.Backend(ZkError.Operation.Add, LibGnarkEIP196.EIP196_ERR_CODE_POINT_NOT_IN_FIELD, 128)
  def offCurveInPairing: ZkError.PointReason =
    ZkError.PointReason.Backend(ZkError.Operation.Pairing, LibGnarkEIP196.EIP196_ERR_CODE_POINT_ON_CURVE_CHECK_FAILED, 192)
}
