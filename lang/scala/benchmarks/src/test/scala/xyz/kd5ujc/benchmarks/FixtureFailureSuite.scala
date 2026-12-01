package xyz.kd5ujc.benchmarks

import scala.util.Try

import xyz.kd5ujc.core.canonical.{Cbor, Preview}
import xyz.kd5ujc.models.jlvm_errors.JlvmErrorKind
import xyz.kd5ujc.numerics.{ArithmeticError, Ratio}

import io.circe.{CursorOp, DecodingFailure, Json}
import scodec.bits.ByteVector
import weaver.FunSuite

import GasCases.VectorOutcome

object FixtureFailureSuite extends FunSuite {
  test("a refused fixture fails with its exact typed cause, and an accepted one is returned") {
    val refused: Either[Throwable, Ratio] = Try(FixtureFailure.get(Ratio.of(BigInt(1), BigInt(0)))).toEither
    val tooLarge: Either[Throwable, Ratio] = Try(FixtureFailure.get(Left(Cbor.TooLarge(64L)): Either[Cbor.TooLarge, Ratio])).toEither
    expect
      .same(Left(FixtureFailure(ArithmeticError.DivisionByZero)), refused)
      .and(expect.same(Left(FixtureFailure(Cbor.TooLarge(64L))), tooLarge))
      .and(expect.same(Ratio.of(BigInt(3), BigInt(6)), Right(FixtureFailure.get(Ratio.of(BigInt(1), BigInt(2))))))
  }

  private def outcome(fields: (String, Json)*): Json = Json.obj("outcome" -> Json.obj(fields*))

  test("a vector's outcome is decoded: its error kind by wire name, its value strictly from canonical CBOR") {
    val invalidCbor = Cbor.decode(ByteVector(0xff)).swap.toOption.map(FixtureFailure(_))
    val nullError = GasCases.vectorOutcome(outcome("error" -> Json.Null, "op" -> Json.fromString("add")))
    expect
      .same(Right(VectorOutcome.Refused(JlvmErrorKind.Type)), GasCases.vectorOutcome(outcome("error" -> Json.fromString("Type"))))
      .and(expect.same(Right(VectorOutcome.False), GasCases.vectorOutcome(outcome("cbor" -> Json.fromString("f4")))))
      .and(expect.same(Right(VectorOutcome.Value), GasCases.vectorOutcome(outcome("cbor" -> Json.fromString("f5")))))
      .and(
        expect.same(
          Left(FixtureFailure(FixtureInvariant.UnknownErrorKind(Preview.of("Bogus")))),
          GasCases.vectorOutcome(outcome("error" -> Json.fromString("Bogus")))
        )
      )
      .and(
        expect.same(
          Left(FixtureFailure(FixtureInvariant.MalformedVector(Preview.of("zz")))),
          GasCases.vectorOutcome(outcome("cbor" -> Json.fromString("zz")))
        )
      )
      .and(expect(invalidCbor.isDefined, "0xff is not a canonical encoding"))
      .and(expect.same(invalidCbor.toLeft(VectorOutcome.Value), GasCases.vectorOutcome(outcome("cbor" -> Json.fromString("ff")))))
      .and(
        expect.same(
          Some(List(CursorOp.DownField("error"), CursorOp.DownField("outcome"))),
          nullError.swap.toOption.collect { case d: DecodingFailure => d.history }
        )
      )
  }
}
