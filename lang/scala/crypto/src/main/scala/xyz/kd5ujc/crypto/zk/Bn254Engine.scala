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

  private def width(b: ByteVector, n: Long, encoding: ZkError.Encoding): Either[ZkError, ByteVector] =
    Either.cond(b.size == n, b, ZkError.Malformed(ZkError.MalformedReason.Width(encoding, n, b.size)))

  /** The pure-Scala implementation ([[Bn254]]): the reference the native engine is checked against. Slow. */
  val reference: Bn254Engine = new Bn254Engine {
    def add(a: ByteVector, b: ByteVector): Either[ZkError, ByteVector] =
      (Bn254.decodeG1(a), Bn254.decodeG1(b)).mapN((p, q) => Bn254.encodeG1(Bn254.addG1(p, q)))

    def mul(p: ByteVector, k: ByteVector): Either[ZkError, ByteVector] =
      (Bn254.decodeG1(p), width(k, 32, ZkError.Encoding.Scalar)).mapN((q, s) =>
        Bn254.encodeG1(Bn254.mulG1(q, BigInt(1, s.toArray).mod(Bn254.R)))
      )

    def pairing(pairs: Vector[(ByteVector, ByteVector)]): Either[ZkError, Boolean] =
      pairs.traverse { case (g1, g2) => (Bn254.decodeG1(g1), Bn254.decodeG2(g2)).tupled }.map(Bn254.pairingProductIsOne)
  }

  /**
   * gnark-crypto (Consensys), through Besu's JNI build of the EIP-196/197 precompiles. Loading extracts and links the
   * native library, an effect at the edge; when Besu's loader has not registered it, the load fails as
   * [[GnarkUnavailable]], on a platform the build does not cover (Linux and macOS, x86-64 and aarch64) or on one it does.
   * Widths are checked here: the precompiles would zero-pad short input.
   */
  def gnark[F[_]: Sync]: F[Bn254Engine] =
    loadGnark(
      Sync[F].delay(LibGnarkEIP196.ENABLED),
      Sync[F].delay(
        supportedPlatform(Option(System.getProperty("os.name")).getOrElse(""), Option(System.getProperty("os.arch")).getOrElse(""))
      ),
      LibGnarkEIP196.eip196_perform_operation
    )

  /** The loader's flag, the platform's support and the entry point, read in that order: [[gnark]] over its parts. */
  private[zk] def loadGnark[F[_]: Sync](registered: F[Boolean], supported: F[Boolean], perform: Perform): F[Bn254Engine] =
    registered.ifM(
      ifTrue = Sync[F].pure(native(perform)),
      ifFalse = supported
        .map(ok => GnarkUnavailable(if (ok) GnarkUnavailability.NotRegistered else GnarkUnavailability.UnsupportedPlatform))
        .flatMap(Sync[F].raiseError[Bn254Engine])
    )

  /** Whether Besu's gnark build covers a platform, by the JVM's `os.name` and `os.arch`: Linux or macOS, x86-64 or aarch64. */
  private[zk] def supportedPlatform(osName: String, osArch: String): Boolean =
    (osName == "Linux" || osName.startsWith("Mac OS X")) && Set("amd64", "x86_64", "aarch64", "arm64")(osArch)

  /**
   * Why gnark is unavailable. Besu's loader exposes only a flag, so a registration that failed is known by the platform
   * being one the build covers; the loader's own failure is not available to retain.
   */
  enum GnarkUnavailability(val message: String) {
    case UnsupportedPlatform extends GnarkUnavailability("Besu's gnark build does not cover this platform")
    case NotRegistered extends GnarkUnavailability("Besu did not register the gnark native library on a platform its build covers")
  }

  final case class GnarkUnavailable(reason: GnarkUnavailability) extends RuntimeException(reason.message)

  /** gnark's entry point: the operation, its input and length, and the output buffer it fills; it returns a status. */
  private[zk] type Perform = (Byte, Array[Byte], Int, Array[Byte]) => Int

  /** The gnark engine over an entry point: [[gnark]]'s is the native library's. */
  private[zk] def native(perform: Perform): Bn254Engine = new Gnark(perform)

  /** gnark's operations: the JNI code, the output it fills, and the curve an off-curve refusal names. */
  private enum GnarkOperation(val operation: ZkError.Operation, val code: Byte, val outputSize: Int, val offCurve: ZkError.PointReason) {
    case Add
        extends GnarkOperation(
          ZkError.Operation.Add,
          LibGnarkEIP196.EIP196_ADD_OPERATION_RAW_VALUE,
          LibGnarkEIP196.EIP196_PREALLOCATE_FOR_RESULT_BYTES,
          ZkError.PointReason.NotOnCurve(ZkError.Group.G1)
        )
    case Mul
        extends GnarkOperation(
          ZkError.Operation.Mul,
          LibGnarkEIP196.EIP196_MUL_OPERATION_RAW_VALUE,
          LibGnarkEIP196.EIP196_PREALLOCATE_FOR_RESULT_BYTES,
          ZkError.PointReason.NotOnCurve(ZkError.Group.G1)
        )

    /** gnark does not say which of a pair's points is off its curve. */
    case Pairing
        extends GnarkOperation(
          ZkError.Operation.Pairing,
          LibGnarkEIP196.EIP196_PAIR_OPERATION_RAW_VALUE,
          LibGnarkEIP196.EIP196_PAIR_PREALLOCATE_FOR_RESULT_BYTES,
          ZkError.PointReason.GnarkNotOnCurve
        )
  }

  private final class Gnark(perform: Perform) extends Bn254Engine {

    /**
     * The precompile's error codes (LibGnarkEIP196). The subgroup check, the pairing length and the pairing's own
     * failure are a pairing's statuses: from an addition or multiplication they are unexpected, as is any status gnark
     * does not define, each keeping its kind (a subgroup check names a point; the others are malformed input).
     */
    private def failure(operation: GnarkOperation, input: ByteVector)(code: Int): ZkError = {
      val isPairing = operation == GnarkOperation.Pairing
      code match {
        case LibGnarkEIP196.EIP196_ERR_CODE_POINT_NOT_IN_FIELD          => ZkError.Malformed(ZkError.MalformedReason.GnarkNonCanonical)
        case LibGnarkEIP196.EIP196_ERR_CODE_POINT_ON_CURVE_CHECK_FAILED => ZkError.InvalidPoint(operation.offCurve)
        case LibGnarkEIP196.EIP196_ERR_CODE_POINT_IN_SUBGROUP_CHECK_FAILED if isPairing =>
          ZkError.InvalidPoint(ZkError.PointReason.NotInSubgroup)
        case LibGnarkEIP196.EIP196_ERR_CODE_POINT_IN_SUBGROUP_CHECK_FAILED =>
          ZkError.InvalidPoint(ZkError.PointReason.GnarkUnexpected(operation.operation, code, input.size))
        case LibGnarkEIP196.EIP196_ERR_CODE_INVALID_INPUT_PAIRING_LENGTH if isPairing =>
          ZkError.Malformed(ZkError.MalformedReason.GnarkPairingLength(input.size))
        case LibGnarkEIP196.EIP196_ERR_CODE_PAIRING_CHECK_ERROR if isPairing => ZkError.Malformed(ZkError.MalformedReason.GnarkPairingError)
        case LibGnarkEIP196.EIP196_ERR_CODE_INVALID_OUTPUT_LENGTH =>
          ZkError.Malformed(ZkError.MalformedReason.GnarkOutputLength(operation.outputSize))
        case other => ZkError.Malformed(ZkError.MalformedReason.GnarkUnexpected(operation.operation, other, input.size))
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
        .leftMap(e => ZkError.Malformed(ZkError.MalformedReason.GnarkFailure(e)))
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
