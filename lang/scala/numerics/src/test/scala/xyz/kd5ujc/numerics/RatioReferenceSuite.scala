package xyz.kd5ujc.numerics

import xyz.kd5ujc.test.fixture

import org.scalacheck.Gen
import weaver.scalacheck.{CheckConfig, Checkers}
import weaver.{Expectations, SimpleIOSuite}

/**
 * Rounding takes a shorter route than its textbook form: one division per rounding. Each must give exactly what the
 * textbook form gives, at every width and sign.
 */
object RatioReferenceSuite extends SimpleIOSuite with Checkers {

  override def checkConfig: CheckConfig = CheckConfig.default.withMinimumSuccessful(1000)

  // ---- references: the forms the fast paths replace, on BigInt's own gcd and division

  private def floorRef(r: Ratio): BigInt = {
    val (n, d) = (r.numerator, r.denominator)
    if (n.signum < 0 && n % d != BigInt(0)) n / d - 1 else n / d
  }

  private def ceilRef(r: Ratio): BigInt = {
    val (n, d) = (r.numerator, r.denominator)
    if (n.signum > 0 && n % d != BigInt(0)) n / d + 1 else n / d
  }

  private def halfUpRef(r: Ratio): BigInt = (r.numerator.abs * 2 + r.denominator) / (r.denominator * 2) * r.numerator.signum

  private def halfEvenRef(r: Ratio): BigInt = {
    val lo = floorRef(r)
    val twiceFraction = (r.numerator - lo * r.denominator) * 2
    if (twiceFraction < r.denominator) lo
    else if (twiceFraction > r.denominator) lo + 1
    else if (lo % 2 == BigInt(0)) lo
    else lo + 1
  }

  // ---- generators

  private val width: Gen[Int] = Gen.frequency(4 -> Gen.choose(0, 140), 3 -> Gen.choose(140, 1100), 3 -> Gen.choose(1100, 4200))

  private def natural(bits: Int): Gen[BigInt] = Gen.choose(BigInt(0), (BigInt(1) << bits) - 1)

  private val natural: Gen[BigInt] = width.flatMap(natural)

  private val positive: Gen[BigInt] = natural.map(_ + 1)

  private val signed: Gen[BigInt] = Gen.zip(natural, Gen.oneOf(1, -1)).map { case (n, s) => n * s }

  /** Rationals wide and narrow, unbalanced both ways, integers, zero and exact halves (the ties). */
  private val ratio: Gen[Ratio] = Gen.oneOf(
    Gen.zip(signed, positive).map { case (n, d) => Ratio.of(n, d).fixture },
    Gen.zip(natural(4096), Gen.choose(1, 1763), Gen.oneOf(1, -1)).map { case (n, k, s) => Ratio.of(n * s, BigInt(5).pow(k)).fixture },
    signed.map(Ratio.integer),
    signed.map(k => Ratio.of(k * 2 + 1, 2).fixture),
    Gen.const(Ratio.Zero)
  )

  // ---- rounding

  test("each rounding equals its previous implementation") {
    forall(ratio) { r =>
      expect
        .same(floorRef(r), r.floor)
        .and(expect.same(ceilRef(r), r.ceil))
        .and(expect.same(halfUpRef(r), r.roundHalfUp))
        .and(expect.same(halfEvenRef(r), r.roundHalfEven))
    }
  }

  pureTest("rounding of both signs, exact integers and ties: floor, ceil, half up, half even") {
    val big = BigInt(2).pow(4095)
    def row(r: Ratio, floor: BigInt, ceil: BigInt, halfUp: BigInt, halfEven: BigInt): Expectations =
      expect.same((floor, ceil, halfUp, halfEven), (r.floor, r.ceil, r.roundHalfUp, r.roundHalfEven))
    def q(n: BigInt, d: BigInt): Ratio = Ratio.of(n, d).fixture
    List(
      row(q(7, 2), 3, 4, 4, 4),
      row(q(-7, 2), -4, -3, -4, -4),
      row(q(5, 2), 2, 3, 3, 2),
      row(q(-5, 2), -3, -2, -3, -2),
      row(q(1, 2), 0, 1, 1, 0),
      row(q(-1, 2), -1, 0, -1, 0),
      row(q(1, 3), 0, 1, 0, 0),
      row(q(-1, 3), -1, 0, 0, 0),
      row(q(2, 3), 0, 1, 1, 1),
      row(q(-2, 3), -1, 0, -1, -1),
      row(q(8, 3), 2, 3, 3, 3),
      row(q(-8, 3), -3, -2, -3, -3),
      row(Ratio.integer(6), 6, 6, 6, 6),
      row(Ratio.integer(-6), -6, -6, -6, -6),
      row(Ratio.Zero, 0, 0, 0, 0),
      row(q(big * 2 + 1, 2), big, big + 1, big + 1, big),
      row(q(-(big * 2 + 1), 2), -big - 1, -big, -big - 1, -big),
      row(q(big * 2 + 3, 2), big + 1, big + 2, big + 2, big + 2),
      row(q(-(big * 2 + 3), 2), -big - 2, -big - 1, -big - 2, -big - 2),
      row(q(big * 3 + 1, 3), big, big + 1, big, big),
      row(q(-(big * 3 + 2), 3), -big - 1, -big, -big - 1, -big - 1),
      row(Ratio.integer(big), big, big, big, big)
    ).reduce(_ and _)
  }
}
