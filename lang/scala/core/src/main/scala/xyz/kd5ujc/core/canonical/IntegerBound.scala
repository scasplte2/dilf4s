package xyz.kd5ujc.core.canonical

/**
 * An end of a schema's integer range as a refusal holds it: exactly within [[IntegerBound.MaxExactBits]] bits of
 * two's complement (-2^128 to 2^128 - 1), which covers every CDDL integer type, and an end past that by its sign and
 * [[MagnitudeBits]]. [[IntegerBound.of]] is the only way to
 * build an exact one, so a refusal is bounded however wide a range a codec was given (conformance.md §8). The range
 * itself is checked against the ends as given.
 */
sealed trait IntegerBound extends Product with Serializable {
  def short: String
}

object IntegerBound {

  /** The widest end held exactly. */
  val MaxExactBits: Int = 128

  sealed abstract case class Exact private[IntegerBound] (value: BigInt) extends IntegerBound {
    def short: String = value.toString
  }

  final case class Wide(negative: Boolean, bits: Int) extends IntegerBound {
    def short: String = s"${if (negative) "-" else ""}<$bits-bit integer>"
  }

  /** `end` as a refusal holds it: an exact end is a fresh copy of its bytes, never the caller's own instance. */
  def of(end: BigInt): IntegerBound =
    Option
      .when(end.bitLength <= MaxExactBits)(BigInt(end.toByteArray))
      .filter(_.bitLength <= MaxExactBits)
      .fold[IntegerBound](Wide(end.signum < 0, MagnitudeBits.of(end)))(fresh => new Exact(fresh) {})
}
