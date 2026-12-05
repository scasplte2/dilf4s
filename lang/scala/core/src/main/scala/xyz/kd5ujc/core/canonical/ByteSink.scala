package xyz.kd5ujc.core.canonical

import java.nio.ByteBuffer

import scala.annotation.tailrec

import scodec.bits.ByteVector

/**
 * Where bytes written piece by piece go, as a state `S` threaded through every write: a buffer that keeps them, or a
 * hash that absorbs them. A writer uses each state once, passing on the one a write returns, so a sink may absorb in
 * place; [[ByteSource]] is the only writer, and its writers are this library's. Byte strings arrive flat
 * ([[FlatBytes]]): one chunk, which a sink can copy from at any offset in O(1).
 */
trait ByteSink[S] {
  def byte(s:  S, b: Int): S
  def bytes(s: S, b: FlatBytes): S
}

object ByteSink {

  /** Keeps the bytes: appending is amortised O(1) per byte, and a byte string is appended without copying. */
  implicit val buffer: ByteSink[ByteVector] = new ByteSink[ByteVector] {
    def byte(s:  ByteVector, b: Int): ByteVector = s :+ b.toByte
    def bytes(s: ByteVector, b: FlatBytes): ByteVector = s ++ b
  }

  /** The buffer to start from: appends share a chunk this long instead of building a node per piece. */
  private[kd5ujc] def emptyBuffer: ByteVector = ByteVector.empty.bufferBy(BufferChunk)

  private val BufferChunk = 4096
}

/**
 * Bytes not yet built, written piece by piece into any [[ByteSink]]: an encoding streamed into a hash never exists
 * whole. A source is a sequence of pieces, written in order by one loop, so concatenating any number of sources stays
 * stack-safe. Each piece uses each sink state once; only this library makes pieces (their constructor is
 * package-private), so every source keeps to that, which lets a hash absorb in place.
 */
final class ByteSource private (private val pieces: Vector[ByteSource.Piece]) {

  def writeTo[S](s: S)(implicit sink: ByteSink[S]): S = pieces.foldLeft(s)((acc, piece) => piece.writeTo(acc))

  /** This source's bytes, then `next`'s. */
  def ++(next: ByteSource): ByteSource = new ByteSource(pieces ++ next.pieces)

  /**
   * The bytes, built into one array: O(their length) memory, so a hash takes the source itself instead. Unbounded: a
   * source has no weight to refuse from, so only this library's tests build one whole; a value's encoding is built
   * within a limit by `Cbor.encodeWithin`.
   */
  private[canonical] def toByteVector: FlatBytes = FlatBytes(writeTo(ByteSink.emptyBuffer))
}

object ByteSource {

  /** One run of bytes, written by one call: a byte, a byte string, or an encoding walked by its own explicit stack. */
  abstract class Piece private[kd5ujc] () {
    def writeTo[S](s: S)(implicit sink: ByteSink[S]): S
  }

  private[kd5ujc] def of(piece: Piece): ByteSource = new ByteSource(Vector(piece))

  val empty: ByteSource = new ByteSource(Vector.empty)

  def byte(b: Int): ByteSource =
    of(new Piece {
      def writeTo[S](s: S)(implicit sink: ByteSink[S]): S = sink.byte(s, b)
    })

  /** The bytes of `b`, flattened once, here ([[FlatBytes]]: O(1) when `b` already is, as every canonical byte string is). */
  def bytes(b: ByteVector): ByteSource = {
    val flat = FlatBytes(b)
    of(new Piece {
      def writeTo[S](s: S)(implicit sink: ByteSink[S]): S = sink.bytes(s, flat)
    })
  }
}

/**
 * An encoding written in place, the sink state of `Cbor.encodeWithin`, local to one call: bytes go into `current` from
 * its start (its position counts them), and once it is full it is kept in `full` while a new array, as long as all the
 * bytes before it, takes over. So a byte costs neither an object nor a copy, and the bytes are copied at most once, when
 * there is more than one array. The caller has checked that the whole encoding fits within `Cbor.MaxEncodedBytes`, so
 * no array outgrows the JVM's. Every array is created here, written only through this state, and leaves only in
 * [[written]], once the writer is done with it.
 *
 * @param full
 *   the arrays already filled, every byte of each written, the latest first
 * @param before
 *   the bytes in `full`
 */
final private[canonical] class Filling private (full: List[Array[Byte]], current: ByteBuffer, before: Long) {

  def byte(b: Int): Filling =
    if (current.hasRemaining) {
      current.put(b.toByte)
      this
    } else next(1L).byte(b)

  /** As many of `b`'s bytes from `from` on as fit in `current`, and how many that is. */
  private def take(b: FlatBytes, from: Long): Int = {
    val n = math.min(b.size - from, current.remaining.toLong).toInt
    b.copyToArray(current.array, current.position, from, n)
    current.position(current.position + n)
    n
  }

  /**
   * The bytes written, in one array: the only one as it is, a view of the bytes written in it (at most
   * [[Filling.Slack]] fewer than its length, as the caller sizes it), or else every array copied once into a new one.
   */
  def written: FlatBytes =
    if (full.isEmpty) FlatBytes(ByteVector.view(current.array, 0, current.position))
    else FlatBytes.view(Filling.joined(full, current.array, current.position, before + current.position))

  /** `current` kept in `full`, and a new array of at least `needed` bytes, as long as all before it. */
  private def next(needed: Long): Filling = {
    val written = before + current.position
    val length = math.min(math.max(needed, written), Cbor.MaxEncodedBytes - written)
    new Filling(current.array :: full, ByteBuffer.allocate(length.toInt), written)
  }
}

private[canonical] object Filling {

  /**
   * What an array of a value's weight is given beyond it: no encoding is shorter than its value's weight, and one
   * without wide numbers is rarely more than a few bytes longer (a text's head, an array's or a map's count past 23).
   */
  val Slack: Long = 16L

  /** An empty encoding with room for `capacity` bytes (at least 1, and at most `Cbor.MaxEncodedBytes`). */
  def apply(capacity: Long): Filling =
    new Filling(Nil, ByteBuffer.allocate(math.min(math.max(capacity, 1L), Cbor.MaxEncodedBytes).toInt), 0L)

  /** `b`'s bytes from `from` on, into as many arrays as they take. */
  @tailrec
  def bytes(s: Filling, b: FlatBytes, from: Long): Filling = {
    val end = from + s.take(b, from)
    if (end < b.size) bytes(s.next(b.size - end), b, end) else s
  }

  /** The full arrays (the latest first), then `lastLength` bytes of `last`, end to end in one array of `length`. */
  private def joined(full: List[Array[Byte]], last: Array[Byte], lastLength: Int, length: Long): Array[Byte] = {
    val out = new Array[Byte](length.toInt)
    System.arraycopy(last, 0, out, length.toInt - lastLength, lastLength)
    copied(full, out, length.toInt - lastLength)
  }

  /** `parts` (the latest first) copied into `out`, the latest ending at `end`. */
  @tailrec
  private def copied(parts: List[Array[Byte]], out: Array[Byte], end: Int): Array[Byte] =
    parts match {
      case Nil => out
      case part :: rest =>
        System.arraycopy(part, 0, out, end - part.length, part.length)
        copied(rest, out, end - part.length)
    }

  implicit val sink: ByteSink[Filling] = new ByteSink[Filling] {
    def byte(s:  Filling, b: Int): Filling = s.byte(b)
    def bytes(s: Filling, b: FlatBytes): Filling = Filling.bytes(s, b, 0L)
  }
}
