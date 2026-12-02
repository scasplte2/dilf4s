package xyz.kd5ujc.jlvm

import xyz.kd5ujc.core.canonical.{CanonicalValue, Cbor}

/**
 * Schedule v2's charges for what an evaluation reads and what it returns (docs/specs/jlvm.md §7, "Inputs and
 * results"). Each is taken before the work it pays for, and each is computed from sizes known before that work: the
 * bytes of an input as given, a rational's part lengths as its encoding states them, a literal's exponent as written,
 * the result's encoded length. Provisional: priced from the red-team's measurements (2026-12-01) pending the
 * calibration campaign.
 *
 * @param inputByte
 *   per byte of an input as given (a program's text or canonical form, the data's encoding)
 * @param inputRationalLimbs2
 *   per unit of `(GcdLimbs + ⌊n/8⌋ + ⌊d/8⌋)^2` of each non-integer rational decoded, for its parts' payload lengths `n`
 *   and `d` in bytes: checking that it is in lowest terms takes a gcd, quadratic in its width
 * @param literalExponent
 *   per unit of each number literal's exponent magnitude (the units the JSON exponent budget counts), before it is
 *   converted
 * @param resultByte
 *   per byte of the result's canonical encoding, which every host encodes, hashes or stores
 */
final case class IoCharges(inputByte: Gas, inputRationalLimbs2: Gas, literalExponent: Gas, resultByte: Gas) {

  /** An input of `bytes` bytes. */
  def input(bytes: Long): Gas = inputByte * bytes

  /** A non-integer rational whose numerator's and denominator's payloads are `numerator` and `denominator` bytes. */
  def rational(numerator: Long, denominator: Long): Gas = {
    val limbs = Gas(GasSchedule.GcdLimbs) + Gas(numerator.max(0L) / 8L) + Gas(denominator.max(0L) / 8L)
    inputRationalLimbs2 * limbs.value * limbs.value
  }

  /** Number literals whose exponents' magnitudes total `magnitude`. */
  def exponents(magnitude: Long): Gas = literalExponent * magnitude

  /** A result whose canonical encoding is `bytes` bytes. */
  def result(bytes: Long): Gas = resultByte * bytes

  /**
   * The result charge on `value` with `left` gas left: `Right` of it when `value`'s encoding is at most the bytes `left`
   * pays for, and otherwise `Left` of the smallest charge over `left`, one byte more than it pays for. The encoding is
   * measured only that far ([[Cbor.encodedLengthWithin]]), so a shared structure that expands past it is not walked.
   * A result's weight bound keeps its encoding far below [[Cbor.MaxEncodedBytes]].
   */
  def resulted(value: CanonicalValue, left: Gas): Either[Gas, Gas] =
    if (resultByte == Gas.Zero) Right(Gas.Zero)
    else {
      val payable = left.value / resultByte.value
      Cbor
        .encodedLengthWithin(value, payable.min(Cbor.MaxEncodedBytes))
        .fold(_ => Left(resultByte * (Gas(payable) + Gas(1L)).value), bytes => Right(result(bytes)))
    }
}

object IoCharges {

  /**
   * Schedule v2's. Each rate is the red-team's worst measured cost per unit, in ns, over the schedule's ns per gas on
   * that backend (the JVM about 240 gas per µs, Rust about 120), at the higher backend, rounded up:
   *   - `inputByte`: the JVM's worst ordinary decoding shape, a map of 46,656 short keys, 1,379 ns/byte (Rust's, empty
   *     texts, 401);
   *   - `inputRationalLimbs2`: a maximal rational (33,219-bit parts, 8,317 bytes, 1,094,116 units) on the JVM, 59 ms
   *     (Rust 26 ms);
   *   - `literalExponent`: `7e-9999` in a program's text on the JVM, 392 ms for 503 literals of magnitude 9,999 (Rust
   *     561 ms, 14 a unit);
   *   - `resultByte`: encoding a 41 MB result on the JVM, 1.78 s (Rust 165 MB in 5.5 s, 4 a byte).
   */
  val V2: IoCharges = IoCharges(inputByte = Gas(331), inputRationalLimbs2 = Gas(13), literalExponent = Gas(19), resultByte = Gas(11))
}
