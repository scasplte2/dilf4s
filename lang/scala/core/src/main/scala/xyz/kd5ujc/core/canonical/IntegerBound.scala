package xyz.kd5ujc.core.canonical

/**
 * An end of a schema's integer range as a refusal holds it: exactly within [[IntegerBound.MaxExactBits]] bits, which
 * covers every CDDL integer type, and a wider end by its sign and bit length. [[IntegerBound.of]] is the only way to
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

  def of(end: BigInt): IntegerBound =
    if (end.bitLength <= MaxExactBits) new Exact(end) {}
    else Wide(end.signum < 0, end.bitLength)
}
