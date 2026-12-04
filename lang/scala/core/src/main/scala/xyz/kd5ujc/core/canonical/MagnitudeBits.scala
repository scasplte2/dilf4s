package xyz.kd5ujc.core.canonical

/**
 * A number as a refusal names it (conformance.md §8): its sign, held beside it, and the bit length of its magnitude,
 * `|v|`'s, so 0 has 0 bits, 1 and -1 have 1, and 2^k and -2^k have k + 1; never its digits. This is not Java's
 * `BigInteger.bitLength`, which gives a negative power of two one bit fewer (-1 has 0 bits there); the data model's
 * width bounds (`MaxIntegerBits`, `MaxRationalBits`) and weights keep that one.
 */
object MagnitudeBits {

  /** `|value|`'s bit length. */
  def of(value: BigInt): Int = value.abs.bitLength

  /** `|value|`'s bit length, `Long.MinValue`'s included (64). */
  def of(value: Long): Int = of(BigInt(value))
}
