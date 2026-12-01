package xyz.kd5ujc.numerics

import cats.kernel.laws.discipline.OrderTests

import xyz.kd5ujc.test.fixture

import org.scalacheck.{Arbitrary, Cogen, Gen}
import weaver.discipline.Discipline
import weaver.scalacheck.Checkers
import weaver.{FunSuite, SimpleIOSuite}

object RatioGens {

  val bigIntGen: Gen[BigInt] = Gen.oneOf(
    Gen.choose(-1000L, 1000L).map(BigInt(_)),
    Gen.choose(1, 300).flatMap(bits => Gen.long.map(l => BigInt(bits, new scala.util.Random(l)) * (if (l % 2 == 0) 1 else -1)))
  )

  val nonZeroGen: Gen[BigInt] = bigIntGen.filter(_ != BigInt(0))

  val ratioGen: Gen[Ratio] =
    for {
      n <- bigIntGen
      d <- nonZeroGen
    } yield Ratio.of(n, d).fixture

  implicit val arbRatio: Arbitrary[Ratio] = Arbitrary(ratioGen)
  implicit val cogenRatio: Cogen[Ratio] = Cogen[(BigInt, BigInt)].contramap(r => (r.numerator, r.denominator))

}

object RatioLawsSuite extends FunSuite with Discipline {
  import RatioGens._

  checkAll("Order[Ratio]", OrderTests[Ratio].order)
}

object RatioSuite extends SimpleIOSuite with Checkers {
  import RatioGens._

  test("construction always yields the reduced form with a positive denominator") {
    forall(Gen.zip(bigIntGen, nonZeroGen)) {
      case (n, d) =>
        Ratio.of(n, d) match {
          case Right(r) =>
            expect(r.denominator > 0, s"denominator should be positive, got ${r.denominator}")
              .and(expect(r.numerator.gcd(r.denominator) == BigInt(1) || r.numerator == BigInt(0), s"$r should be reduced"))
              .and(expect(r.numerator * d == n * r.denominator, s"$r should equal $n/$d"))
          case Left(e) => Left(e).fixture
        }
    }
  }

  pureTest("half-even rounding: ties to the even neighbour, everything else to the nearest") {
    def r(n: Int, d: Int) = Ratio.of(BigInt(n), BigInt(d)).fixture.roundHalfEven
    expect
      .same(BigInt(2), r(5, 2))
      .and(expect.same(BigInt(4), r(7, 2)))
      .and(expect.same(BigInt(-2), r(-5, 2)))
      .and(expect.same(BigInt(-4), r(-7, 2)))
      .and(expect.same(BigInt(0), r(1, 2)))
      .and(expect.same(BigInt(3), r(8, 3)))
      .and(expect.same(BigInt(-3), r(-8, 3)))
      .and(expect.same(BigInt(7), r(7, 1)))
  }

  test("half-even rounding lands within 1/2 of the value") {
    forall(RatioGens.ratioGen) { x =>
      val diff = (Ratio.integer(x.roundHalfEven) - x).abs
      expect(diff <= Ratio.of(1, 2).fixture)
    }
  }

  test("zero has the single representation 0/1") {
    forall(nonZeroGen)(d => expect.same(Right(Ratio.Zero), Ratio.of(0, d)))
  }

  pureTest("a zero denominator is a typed error, not an exception") {
    expect
      .same(Left(ArithmeticError.DivisionByZero), Ratio.of(1, 0))
      .and(expect.same(Left(ArithmeticError.DivisionByZero), Ratio.One / Ratio.Zero))
      .and(expect.same(Left(ArithmeticError.DivisionByZero), Ratio.Zero.inverse))
      .and(expect.same(Left(ArithmeticError.DivisionByZero), Ratio.Zero.pow(-1)))
  }

  test("addition and subtraction are inverse") {
    forall(Gen.zip(ratioGen, ratioGen)) { case (a, b) => expect.same(a, (a + b) - b) }
  }

  test("multiplication and division are inverse for a non-zero divisor") {
    forall(Gen.zip(ratioGen, ratioGen.filter(_.signum != 0))) { case (a, b) => expect.same(Right(a), (a * b) / b) }
  }

  test("pow with a negative exponent equals the inverse of the positive power") {
    forall(Gen.zip(ratioGen.filter(_.signum != 0), Gen.choose(1, 6))) {
      case (a, k) =>
        expect.same(a.pow(k).flatMap(_.inverse), a.pow(-k))
    }
  }

  test("pow builds exactly the fraction the reducing constructor gives for the parts' powers") {
    forall(Gen.zip(ratioGen, Gen.choose(-6, 6))) {
      case (a, k) =>
        val expected =
          if (k >= 0) Ratio.of(a.numerator.pow(k), a.denominator.pow(k))
          else Ratio.of(a.denominator.pow(-k), a.numerator.pow(-k))
        val got = a.pow(k)
        expect
          .same(expected, got)
          .and(expect.same(expected.map(r => (r.numerator, r.denominator)), got.map(r => (r.numerator, r.denominator))))
    }
  }

  pureTest("pow keeps the reduced form at its edges: zero, one, signs and the exponents 0 and 1") {
    def parts(r: Either[ArithmeticError, Ratio]): Either[ArithmeticError, (BigInt, BigInt)] = r.map(x => (x.numerator, x.denominator))
    val third = Ratio.of(-2, 3).fixture
    expect
      .same(Right((BigInt(1), BigInt(1))), parts(Ratio.Zero.pow(0)))
      .and(expect.same(Right((BigInt(0), BigInt(1))), parts(Ratio.Zero.pow(5))))
      .and(expect.same(Left(ArithmeticError.DivisionByZero), parts(Ratio.Zero.pow(-5))))
      .and(expect.same(Right((BigInt(1), BigInt(1))), parts(third.pow(0))))
      .and(expect.same(Right((BigInt(-2), BigInt(3))), parts(third.pow(1))))
      .and(expect.same(Right((BigInt(4), BigInt(9))), parts(third.pow(2))))
      .and(expect.same(Right((BigInt(-8), BigInt(27))), parts(third.pow(3))))
      .and(expect.same(Right((BigInt(-3), BigInt(2))), parts(third.pow(-1))))
      .and(expect.same(Right((BigInt(9), BigInt(4))), parts(third.pow(-2))))
      .and(expect.same(Right((BigInt(-27), BigInt(8))), parts(third.pow(-3))))
      .and(expect.same(Right((BigInt(1), BigInt(1024))), parts(Ratio.integer(-2).pow(-10))))
      .and(expect.same(Right((BigInt(-1), BigInt(2048))), parts(Ratio.integer(-2).pow(-11))))
  }

  test("inverse is the reducing constructor's fraction with the parts swapped") {
    forall(ratioGen) { a =>
      val expected = Ratio.of(a.denominator, a.numerator)
      expect
        .same(expected, a.inverse)
        .and(expect.same(expected.map(r => (r.numerator, r.denominator)), a.inverse.map(r => (r.numerator, r.denominator))))
    }
  }

  test("floor <= value <= ceil, differing by at most one") {
    forall(ratioGen) { r =>
      val (f, c) = (Ratio.integer(r.floor), Ratio.integer(r.ceil))
      expect(f <= r, s"floor $f should be <= $r")
        .and(expect(r <= c, s"ceil $c should be >= $r"))
        .and(expect(r.ceil - r.floor <= 1, s"floor/ceil of $r should differ by at most 1"))
    }
  }

  test("rem keeps the dividend's sign and is smaller than the divisor in magnitude") {
    forall(Gen.zip(ratioGen, ratioGen.filter(_.signum != 0))) {
      case (a, b) =>
        a.rem(b) match {
          case Right(r) =>
            expect(r.signum == 0 || r.signum == a.signum, s"rem($a, $b) = $r should follow the dividend's sign")
              .and(expect(r.abs < b.abs, s"|rem($a, $b)| = ${r.abs} should be < ${b.abs}"))
          case Left(e) => Left(e).fixture
        }
    }
  }

  pureTest("decimal conversion is exact and bounded") {
    expect
      .same(Ratio.of(1, 10), Ratio.fromBigDecimal(BigDecimal("0.1")))
      .and(expect.same(Right(Ratio.One), Ratio.fromBigDecimal(BigDecimal("1.000"))))
      .and(expect.same(Right(Ratio.integer(BigInt("9007199254740993"))), Ratio.fromBigDecimal(BigDecimal("9007199254740993"))))
      .and(expect.same(Right(Ratio.integer(1200)), Ratio.fromBigDecimal(BigDecimal("1.2E3"))))
      .and(
        expect.same(
          Left(ArithmeticError.ScaleOutOfRange(2000000000, Ratio.DefaultMaxDecimalScale)),
          Ratio.fromBigDecimal(BigDecimal("1e-2000000000"))
        )
      )
  }

  pureTest("a decimal is reduced by 2 and 5 alone, exactly as by its gcd with 10^scale") {
    val numerators = List[BigInt](0, 1, -1, 2, 5, 10, 16, 25, 125, 640, 3125, -7812500, 999, 1000000, 2048000000) ++
      List(BigInt(5).pow(20000), BigInt(2).pow(20000) * 3)
    (for {
      n     <- numerators
      scale <- List(0, 1, 2, 3, 7, 8, 9, 64, 1000, 10000)
    } yield expect(Ratio.of(n, BigInt(10).pow(scale)) == Ratio.fromDecimal(n, scale), s"${n.bitLength}-bit / 10^$scale"))
      .reduce(_ and _)
  }

  pureTest("a denominator is factored in at most four divisions and exponentiations, whatever its width") {
    val (two, five) = (BigInt(2), BigInt(5))
    val cases = List(
      two.pow(33219)              -> Some((33219, 0)),
      five.pow(14306)             -> Some((0, 14306)),
      two.pow(3) * five.pow(9000) -> Some((3, 9000)),
      five.pow(14000) * 3         -> None,
      two.pow(100) * 3            -> None,
      five                        -> Some((0, 1)),
      BigInt(1)                   -> Some((0, 0))
    )
    val powers = ((1 to 300) ++ List(1000, 4096, 9999, 10000, 10001, 14306)).map(b => five.pow(b) -> Some((0, b)))
    (cases ++ powers).map {
      case (d, expected) =>
        val (factors, steps) = Ratio.twosAndFives(d)
        expect.same(expected, factors).and(expect(steps <= 4, s"$steps divisions and exponentiations for ${d.bitLength} bits"))
    }
      .reduce(_ and _)
      .and(expect.same(2, Ratio.twosAndFives(five.pow(14306))._2))
      .and(
        expect.same(
          List(Some(33219), Some(14306), scala.None),
          List(two.pow(33219), five.pow(14306), five * 3).map(d => Ratio.of(1, d).fixture.decimalScale)
        )
      )
  }

  pureTest("decimal rendering is exact for terminating values and absent otherwise") {
    expect
      .same(Some("0.1"), Ratio.of(1, 10).fixture.toDecimalString)
      .and(expect.same(Some("-0.375"), Ratio.of(-3, 8).fixture.toDecimalString))
      .and(expect.same(Some("12"), Ratio.integer(12).toDecimalString))
      .and(expect.same(None, Ratio.of(1, 3).fixture.toDecimalString))
  }

  test("terminating decimals round-trip through their rendering") {
    forall(Gen.zip(bigIntGen, Gen.choose(0, 40))) {
      case (unscaled, scale) =>
        val r = Ratio.fromDecimal(unscaled, scale)
        expect.same(
          r,
          r.flatMap(x => x.toDecimalString.toRight(ArithmeticError.DivisionByZero).flatMap(s => Ratio.fromBigDecimal(BigDecimal(s))))
        )
    }
  }
}
