package xyz.kd5ujc.core.canonical

import cats.syntax.all._

import scala.annotation.tailrec

import xyz.kd5ujc.models.codec_errors.PreviewRefusal

/**
 * Caller text as a diagnostic may show it (docs/specs/conformance.md §8): its first [[Preview.MaxCodePoints]] code
 * points, each unpaired surrogate replaced by U+FFFD, and its whole length in UTF-8 bytes, an unpaired surrogate
 * counting 3. [[Preview.of]] is the only way to build one, and it truncates, so an error holding a preview holds at most
 * that much of what the caller sent, however long the text was.
 */
sealed abstract case class Preview private (head: String, length: Long) {

  /** Whether the text was longer than [[head]]. */
  def truncated: Boolean = Preview.utf8Length(head) < length

  /** The head with JSON's escapes, then `…` when truncated: a path segment's form. */
  def short: String = Preview.escape(head) + (if (truncated) "…" else "")

  /** The head quoted, `…` when truncated, and the length: `"abc" (UTF-8 length 3)`. */
  override def toString: String = s"\"${Preview.escape(head)}\"${if (truncated) "…" else ""} (UTF-8 length $length)"
}

object Preview {

  /** The most code points a preview keeps. */
  val MaxCodePoints: Int = 32

  /** The preview of `s`: O(MaxCodePoints) to copy, and one scan, without allocation, to measure. */
  def of(s: String): Preview = new Preview(head(s, 0, 0, Vector.empty), utf8Length(s)) {}

  /** The longest text a decoded preview may describe: 2^53 - 1 UTF-8 bytes, which every SDK holds exactly. */
  val MaxDecodedLength: Long = (1L << 53) - 1

  /**
   * The preview a codec decodes from its normative fields, exactly when [[of]] could have produced it from some text
   * (conformance.md section 8), refused otherwise, in this order: a head of more than [[MaxCodePoints]] code points
   * (counted only that far); a length below the head's UTF-8 length; a head of fewer code points whose length says the
   * text was longer. A decoded head is well-formed text, so it holds no surrogate of its own.
   */
  private[canonical] def decoded(head: String, length: Long): Either[PreviewRefusal, Preview] = {
    val points = codePoints(head, 0, 0)
    // the head is measured only once its code points are known to be few: a long head is refused unread past them
    if (points > MaxCodePoints) PreviewRefusal.HeadTooLong.asLeft
    else {
      val bytes = utf8Length(head)
      if (length < bytes) PreviewRefusal.LengthBelowHead.asLeft
      else if (points < MaxCodePoints && length > bytes) PreviewRefusal.HeadNotFull.asLeft
      else (new Preview(head, length) {}).asRight
    }
  }

  /** The code points of `s` from `i`, counted only to one past [[MaxCodePoints]]. */
  @tailrec
  private def codePoints(s: String, i: Int, n: Int): Int =
    if (i >= s.length || n > MaxCodePoints) n else codePoints(s, i + Character.charCount(s.codePointAt(i)), n + 1)

  @tailrec
  private def head(s: String, i: Int, n: Int, acc: Vector[Int]): String =
    if (i >= s.length || n >= MaxCodePoints) new String(acc.toArray, 0, acc.size)
    else {
      val c = s.codePointAt(i)
      head(s, i + Character.charCount(c), n + 1, acc :+ (if (c >= 0xd800 && c <= 0xdfff) 0xfffd else c))
    }

  /** The UTF-8 length of `s`, an unpaired surrogate counting 3 (as its replacement, U+FFFD). */
  private def utf8Length(s: String): Long = measure(s, 0, 0L)

  @tailrec
  private def measure(s: String, i: Int, acc: Long): Long =
    if (i >= s.length) acc
    else {
      val c = s.codePointAt(i)
      measure(s, i + Character.charCount(c), acc + (if (c < 0x80) 1 else if (c < 0x800) 2 else if (c < 0x10000) 3 else 4))
    }

  private def escape(s: String): String =
    s.flatMap {
      case '"'                       => "\\\""
      case '\\'                      => "\\\\"
      case c if c < ' ' || c == 0x7f => f"\\u${c.toInt}%04x"
      case c                         => c.toString
    }
}
