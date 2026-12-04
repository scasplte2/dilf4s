package xyz.kd5ujc.crypto.zk

import cats.effect.Sync
import cats.syntax.all._

import org.hyperledger.besu.nativelib.gnark.LibGnarkEIP196
import scodec.bits.ByteVector

/**
 * BN254 group arithmetic as the EVM precompiles define it (EIP-196, EIP-197), on exact-width bytes: G1 points are 64
 * bytes `x || y` with `(0, 0)` the identity, G2 points 128 bytes in EIP-197 order, scalars 32 bytes. An engine validates
 * every point it reads (canonical coordinates, on the curve, G2 in the order-r subgroup): malformed or invalid input is a
 * [[ZkError]], never an exception.
 */
trait Bn254Engine {

  /** `a + b`. */
  def add(a: ByteVector, b: ByteVector): Either[ZkError, ByteVector]

  /** `k · p`, for any 256-bit `k` (G1 has prime order r, so this is `(k mod r) · p`). */
  def mul(p: ByteVector, k: ByteVector): Either[ZkError, ByteVector]

  /** Whether the product of `e(g1, g2)` over the pairs is one; no pairs is true. */
  def pairing(pairs: Vector[(ByteVector, ByteVector)]): Either[ZkError, Boolean]
}

object Bn254Engine {

  private def sized(actual: Long, n: Long, encoding: ZkError.Encoding): Either[ZkError, Unit] =
    Either.cond(actual == n, (), ZkError.Malformed(ZkError.MalformedReason.Width(encoding, n, actual)))

  private def width(b: ByteVector, n: Long, encoding: ZkError.Encoding): Either[ZkError, ByteVector] =
    sized(b.size, n, encoding).as(b)

  /**
   * [[Bn254Engine.add]]'s widths from the arguments' lengths alone, in every engine's order (docs/specs/zk.md section 1):
   * a binding that copies its arguments measures them with this first, so a refusal of a width copies nothing.
   */
  def addWidths(a: Long, b: Long): Either[ZkError, Unit] =
    sized(a, 64, ZkError.Encoding.G1Point) >> sized(b, 64, ZkError.Encoding.G1Point)

  /** [[Bn254Engine.mul]]'s widths from the arguments' lengths alone: the point's, then the scalar's. */
  def mulWidths(p: Long, k: Long): Either[ZkError, Unit] =
    sized(p, 64, ZkError.Encoding.G1Point) >> sized(k, 32, ZkError.Encoding.Scalar)

  /** [[Bn254Engine.pairing]]'s widths from each pair's lengths alone: each pair's G1 point, then its G2 point, in order. */
  def pairingWidths(pairs: Vector[(Long, Long)]): Either[ZkError, Unit] =
    pairs.traverse_ { case (g1, g2) => sized(g1, 64, ZkError.Encoding.G1Point) >> sized(g2, 128, ZkError.Encoding.G2Point) }

  /**
   * The pure-Scala implementation ([[Bn254]]): the reference the native engine is checked against. Slow. Every
   * argument's width is checked before any point is decoded (docs/specs/zk.md section 1), as the gnark engine must.
   */
  val reference: Bn254Engine = new Bn254Engine {
    def add(a: ByteVector, b: ByteVector): Either[ZkError, ByteVector] =
      (width(a, 64, ZkError.Encoding.G1Point), width(b, 64, ZkError.Encoding.G1Point)).tupled.flatMap {
        case (x, y) => (Bn254.decodeG1(x), Bn254.decodeG1(y)).mapN((p, q) => Bn254.encodeG1(Bn254.addG1(p, q)))
      }

    def mul(p: ByteVector, k: ByteVector): Either[ZkError, ByteVector] =
      (width(p, 64, ZkError.Encoding.G1Point), width(k, 32, ZkError.Encoding.Scalar)).tupled.flatMap {
        case (x, s) => Bn254.decodeG1(x).map(q => Bn254.encodeG1(Bn254.mulG1(q, BigInt(1, s.toArray).mod(Bn254.R))))
      }

    def pairing(pairs: Vector[(ByteVector, ByteVector)]): Either[ZkError, Boolean] =
      pairs.traverse { case (g1, g2) => (width(g1, 64, ZkError.Encoding.G1Point), width(g2, 128, ZkError.Encoding.G2Point)).tupled }
        .flatMap(_.traverse { case (g1, g2) => (Bn254.decodeG1(g1), Bn254.decodeG2(g2)).tupled })
        .map(Bn254.pairingProductIsOne)
  }

  /**
   * gnark-crypto (Consensys), through Besu's JNI build of the EIP-196/197 precompiles. Loading extracts and links the
   * native library, an effect at the edge; when Besu's loader has not registered it, the load fails as
   * [[GnarkUnavailable]]. Widths are checked here: the precompiles would zero-pad short input.
   */
  def gnark[F[_]: Sync]: F[Bn254Engine] =
    loadGnark(Sync[F].delay(LibGnarkEIP196.ENABLED), LibGnarkEIP196.eip196_perform_operation)

  /** The loader's flag, then the entry point: [[gnark]] over its parts. */
  private[zk] def loadGnark[F[_]: Sync](registered: F[Boolean], perform: Perform): F[Bn254Engine] =
    registered.ifM(ifFalse = Sync[F].raiseError[Bn254Engine](GnarkUnavailable()), ifTrue = Sync[F].pure(native(perform)))

  /**
   * Besu's loader did not register the gnark native library. Its API exposes only that flag, so neither the cause (an
   * uncovered platform, a failed extraction or link) nor the loader's own failure is available to report or retain.
   */
  final case class GnarkUnavailable() extends RuntimeException("Besu's loader did not register the gnark native library")

  /** gnark's entry point: the operation, its input and length, and the output buffer it fills; it returns a status. */
  private[zk] type Perform = (Byte, Array[Byte], Int, Array[Byte]) => Int

  /** The gnark engine over an entry point: [[gnark]]'s is the native library's. */
  private[zk] def native(perform: Perform): Bn254Engine = new Gnark(perform)

  /**
   * gnark's operations: the JNI code, the output it fills, and the curve an off-curve refusal names: G1 for an addition
   * or multiplication, which read only G1 points; none for a pairing, whose status does not say which of a pair's
   * points is off its curve.
   */
  private enum GnarkOperation(val operation: ZkError.Operation, val code: Byte, val outputSize: Int, val offCurve: Option[ZkError.Group]) {
    case Add
        extends GnarkOperation(
          ZkError.Operation.Add,
          LibGnarkEIP196.EIP196_ADD_OPERATION_RAW_VALUE,
          LibGnarkEIP196.EIP196_PREALLOCATE_FOR_RESULT_BYTES,
          Some(ZkError.Group.G1)
        )
    case Mul
        extends GnarkOperation(
          ZkError.Operation.Mul,
          LibGnarkEIP196.EIP196_MUL_OPERATION_RAW_VALUE,
          LibGnarkEIP196.EIP196_PREALLOCATE_FOR_RESULT_BYTES,
          Some(ZkError.Group.G1)
        )
    case Pairing
        extends GnarkOperation(
          ZkError.Operation.Pairing,
          LibGnarkEIP196.EIP196_PAIR_OPERATION_RAW_VALUE,
          LibGnarkEIP196.EIP196_PAIR_PREALLOCATE_FOR_RESULT_BYTES,
          None
        )
  }

  private final class Gnark(perform: Perform) extends Bn254Engine {

    /**
     * The precompile's error codes (LibGnarkEIP196). An off-curve point is `NotOnCurve` where the operation names its
     * group, and a pairing's subgroup check is `NotInSubgroup` (only G2 has one); every other status is `Backend`,
     * keeping its kind: a point's status (off the curve in a pairing, or a subgroup check from an operation that reads
     * no G2 point) is an invalid point, any other (a coordinate not below p, which gnark does not name; the pairing
     * length; the pairing's own failure; the output width; a status gnark does not define) malformed input.
     */
    private def failure(operation: GnarkOperation, input: ByteVector)(code: Int): ZkError = {
      val isPairing = operation == GnarkOperation.Pairing
      def backend = ZkError.PointReason.Backend(operation.operation, code, input.size)
      code match {
        case LibGnarkEIP196.EIP196_ERR_CODE_POINT_ON_CURVE_CHECK_FAILED =>
          ZkError.InvalidPoint(operation.offCurve.fold(backend)(ZkError.PointReason.NotOnCurve(_)))
        case LibGnarkEIP196.EIP196_ERR_CODE_POINT_IN_SUBGROUP_CHECK_FAILED if isPairing =>
          ZkError.InvalidPoint(ZkError.PointReason.NotInSubgroup)
        case LibGnarkEIP196.EIP196_ERR_CODE_POINT_IN_SUBGROUP_CHECK_FAILED => ZkError.InvalidPoint(backend)
        case other => ZkError.Malformed(ZkError.MalformedReason.Backend(operation.operation, other, input.size))
      }
    }

    /**
     * One call into the library, with a fresh output buffer that never escapes. A failure it throws is retained: a
     * non-fatal one, or the native method failing to link (a `LinkageError`, which `NonFatal` does not cover).
     */
    private def run(operation: GnarkOperation, input: ByteVector): Either[ZkError, ByteVector] = {
      val out = new Array[Byte](operation.outputSize)
      Either
        .catchOnly[UnsatisfiedLinkError](Either.catchNonFatal(perform(operation.code, input.toArray, input.size.toInt, out)))
        .leftWiden[Throwable]
        .flatten
        .leftMap(e => ZkError.Malformed(ZkError.MalformedReason.BackendFailure(operation.operation, input.size, e)))
        .flatMap(code => Either.cond(code == LibGnarkEIP196.EIP196_ERR_CODE_SUCCESS, ByteVector.view(out), failure(operation, input)(code)))
    }

    def add(a: ByteVector, b: ByteVector): Either[ZkError, ByteVector] =
      (width(a, 64, ZkError.Encoding.G1Point), width(b, 64, ZkError.Encoding.G1Point)).tupled.flatMap {
        case (x, y) => run(GnarkOperation.Add, x ++ y)
      }

    def mul(p: ByteVector, k: ByteVector): Either[ZkError, ByteVector] =
      (width(p, 64, ZkError.Encoding.G1Point), width(k, 32, ZkError.Encoding.Scalar)).tupled.flatMap {
        case (x, s) => run(GnarkOperation.Mul, x ++ s)
      }

    def pairing(pairs: Vector[(ByteVector, ByteVector)]): Either[ZkError, Boolean] =
      if (pairs.isEmpty) true.asRight
      else
        pairs.traverse { case (g1, g2) => (width(g1, 64, ZkError.Encoding.G1Point), width(g2, 128, ZkError.Encoding.G2Point)).mapN(_ ++ _) }
          .flatMap(ps => run(GnarkOperation.Pairing, ps.foldLeft(ByteVector.empty)(_ ++ _)))
          .map(out => out == ByteVector.low(31) :+ 1.toByte)
  }
}
