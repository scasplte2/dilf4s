package xyz.kd5ujc.benchmarks

import scala.util.Try

import xyz.kd5ujc.core.canonical.Cbor
import xyz.kd5ujc.numerics.{ArithmeticError, Ratio}

import weaver.FunSuite

object FixtureFailureSuite extends FunSuite {
  test("a refused fixture fails with its exact typed cause, and an accepted one is returned") {
    val refused: Either[Throwable, Ratio] = Try(FixtureFailure.get(Ratio.of(BigInt(1), BigInt(0)))).toEither
    val tooLarge: Either[Throwable, Ratio] = Try(FixtureFailure.get(Left(Cbor.TooLarge(64L)): Either[Cbor.TooLarge, Ratio])).toEither
    expect
      .same(Left(FixtureFailure(ArithmeticError.DivisionByZero)), refused)
      .and(expect.same(Left(FixtureFailure(Cbor.TooLarge(64L))), tooLarge))
      .and(expect.same(Ratio.of(BigInt(3), BigInt(6)), Right(FixtureFailure.get(Ratio.of(BigInt(1), BigInt(2))))))
  }
}
