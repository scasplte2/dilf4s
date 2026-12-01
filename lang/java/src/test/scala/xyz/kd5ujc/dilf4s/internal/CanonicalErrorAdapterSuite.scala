package xyz.kd5ujc.dilf4s.internal

import xyz.kd5ujc.core.canonical.{
  CanonicalError,
  IntegerBound,
  JsonDecoderPath,
  JsonDecoderReason,
  JsonKind,
  JsonPathSegment,
  Preview,
  SchemaReason
}
import xyz.kd5ujc.dilf4s.error.TypeMismatch

import weaver.FunSuite

object CanonicalErrorAdapterSuite extends FunSuite {
  test("typed schema refusals render only at the Java boundary") {
    val cases = Vector(
      SchemaReason
        .IntegerRange(4, Some(IntegerBound.of(BigInt(0))), Some(IntegerBound.of(BigInt(12)))) -> "integer of 4 bits outside 0..12",
      SchemaReason.IntegerRange(65, Some(IntegerBound.of(BigInt(0))), None)                   -> "integer of 65 bits outside 0..",
      SchemaReason.IntegerRange(
        0,
        Some(IntegerBound.of(BigInt(1))),
        Some(IntegerBound.of(-(BigInt(1) << 1000)))
      ) -> "integer of 0 bits outside 1..-<1000-bit integer>",
      SchemaReason.IntegerRange(
        65,
        Some(IntegerBound.of(BigInt(0))),
        Some(IntegerBound.of((BigInt(1) << 64) - 1))
      )                                                  -> "integer of 65 bits outside 0..18446744073709551615",
      SchemaReason.ByteSize(0, 1, Some(8))               -> "byte string of 0 bytes outside the schema size",
      SchemaReason.TextSize(7, 2, Some(4))               -> "text of 7 UTF-8 bytes outside the schema size",
      SchemaReason.ArraySize(0, 1, None)                 -> "array of 0 elements outside the schema size",
      SchemaReason.ScaleBound(-1, 10000)                 -> "the scale bound is not an integer from 0 to 10000",
      SchemaReason.PatternMismatch(Preview.of("[a-z]+")) -> "text does not match [a-z]+",
      SchemaReason.JsonDecoderRefusal(
        JsonDecoderReason.WrongType(Preview.of("Int"), JsonKind.String),
        Some(JsonDecoderPath.of(Vector(JsonPathSegment.Key(Preview.of("n")), JsonPathSegment.Index(2))))
      ) -> "JSON decoder refusal: expected Int, got string at .n[2]"
    )
    cases.foldLeft(expect.same(10, cases.size)) {
      case (acc, (reason, message)) =>
        acc.and(expect.same(new TypeMismatch(message), Errors.canonicalError(CanonicalError.TypeMismatch(reason))))
    }
  }
}
