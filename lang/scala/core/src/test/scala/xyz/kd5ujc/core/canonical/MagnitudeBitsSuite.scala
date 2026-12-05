package xyz.kd5ujc.core.canonical

import weaver.SimpleIOSuite

/** A number's bit length as a refusal names it (conformance.md §8): its magnitude's, beside its sign. */
object MagnitudeBitsSuite extends SimpleIOSuite {

  pureTest("a number's bit length is its magnitude's: -1, 0, 1, 2^k and -2^k") {
    val k = 100
    expect
      .same(1, MagnitudeBits.of(BigInt(-1)))
      .and(expect.same(0, MagnitudeBits.of(BigInt(0))))
      .and(expect.same(1, MagnitudeBits.of(BigInt(1))))
      .and(expect.same(k + 1, MagnitudeBits.of(BigInt(1) << k)))
      .and(expect.same(k + 1, MagnitudeBits.of(-(BigInt(1) << k))))
      .and(expect.same(k, MagnitudeBits.of((BigInt(1) << k) - 1)))
      .and(expect.same(k, MagnitudeBits.of(-(BigInt(1) << k) + 1)))
      .and(expect.same(64, MagnitudeBits.of(Long.MinValue)))
      .and(expect.same(63, MagnitudeBits.of(Long.MaxValue)))
      .and(expect.same(1, MagnitudeBits.of(-1L)))
  }

  pureTest("Java's bit length differs only for a negative power of two") {
    val minusTwoTo100 = BigInt(-1) << 100
    expect
      .same(0, BigInt(-1).bitLength)
      .and(expect.same(100, minusTwoTo100.bitLength))
      .and(expect.same(101, MagnitudeBits.of(minusTwoTo100)))
      .and(expect.same(MagnitudeBits.of(BigInt(-3)), BigInt(-3).bitLength))
  }
}
