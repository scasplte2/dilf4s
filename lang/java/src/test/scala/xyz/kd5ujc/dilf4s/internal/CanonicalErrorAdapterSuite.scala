package xyz.kd5ujc.dilf4s.internal

import java.util.{Optional, OptionalInt, OptionalLong}

import scala.jdk.CollectionConverters._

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
import xyz.kd5ujc.dilf4s.error.{CanonicalError => JCanonical, Preview => JPreview, SchemaReason => JReason}

import weaver.FunSuite

/** The reference's schema refusals reach Java typed, case for case: no reason is rendered at the binding's boundary. */
object CanonicalErrorAdapterSuite extends FunSuite {

  private def exact(n: BigInt): Optional[JReason.IntegerBound] = Optional.of(new JReason.IntegerBound.Exact(n.bigInteger))

  test("every schema reason maps to its Java record, sizes, bounds and previews typed") {
    val cases: Vector[(SchemaReason, JReason)] = Vector(
      SchemaReason.IntegerRange(4, Some(IntegerBound.of(BigInt(0))), Some(IntegerBound.of(BigInt(12)))) ->
      new JReason.IntegerRange(4, exact(0), exact(12)),
      SchemaReason.IntegerRange(65, Some(IntegerBound.of(BigInt(0))), None) ->
      new JReason.IntegerRange(65, exact(0), Optional.empty[JReason.IntegerBound]()),
      SchemaReason.IntegerRange(0, Some(IntegerBound.of(BigInt(1))), Some(IntegerBound.of(-(BigInt(1) << 1000)))) ->
      new JReason.IntegerRange(0, exact(1), Optional.of(new JReason.IntegerBound.Wide(true, 1000))),
      SchemaReason.IntegerRange(65, Some(IntegerBound.of(BigInt(0))), Some(IntegerBound.of((BigInt(1) << 64) - 1))) ->
      new JReason.IntegerRange(65, exact(0), exact((BigInt(1) << 64) - 1)),
      SchemaReason.ByteSize(0, 1, Some(8))               -> new JReason.ByteSize(0, 1, OptionalLong.of(8)),
      SchemaReason.TextSize(7, 2, Some(4))               -> new JReason.TextSize(7, 2, OptionalLong.of(4)),
      SchemaReason.TextSize(7, 2, None)                  -> new JReason.TextSize(7, 2, OptionalLong.empty()),
      SchemaReason.ArraySize(0, 1, None)                 -> new JReason.ArraySize(0, 1, OptionalInt.empty()),
      SchemaReason.ArraySize(9, 1, Some(4))              -> new JReason.ArraySize(9, 1, OptionalInt.of(4)),
      SchemaReason.ScaleBound(-1, 10000)                 -> new JReason.ScaleBound(-1, 10000),
      SchemaReason.PatternMismatch(Preview.of("[a-z]+")) -> new JReason.PatternMismatch(new JPreview("[a-z]+", 6, false)),
      SchemaReason.JsonDecoderRefusal(
        JsonDecoderReason.WrongType(Preview.of("Int"), JsonKind.String),
        Some(JsonDecoderPath.of(Vector(JsonPathSegment.Key(Preview.of("n")), JsonPathSegment.Index(2))))
      ) -> new JReason.JsonDecoderRefusal(
        new JReason.JsonDecoderReason.WrongType(new JPreview("Int", 3, false), JReason.JsonKind.STRING),
        Optional.of(
          new JReason.JsonDecoderPath(
            java.util.List.of(new JReason.JsonPathSegment.Key(new JPreview("n", 1, false)), new JReason.JsonPathSegment.Index(2)),
            2
          )
        )
      ),
      SchemaReason.JsonDecoderRefusal(JsonDecoderReason.MissingField, Some(JsonDecoderPath.of(Vector.empty))) ->
      new JReason.JsonDecoderRefusal(
        new JReason.JsonDecoderReason.MissingField(),
        Optional.of(new JReason.JsonDecoderPath(java.util.List.of(), 0))
      ),
      SchemaReason.JsonDecoderRefusal(JsonDecoderReason.Custom(Preview.of("no")), None) ->
      new JReason.JsonDecoderRefusal(
        new JReason.JsonDecoderReason.Custom(new JPreview("no", 2, false)),
        Optional.empty[JReason.JsonDecoderPath]()
      )
    )
    cases.foldLeft(expect.same(14, cases.size)) {
      case (acc, (reason, java)) =>
        acc.and(
          expect.same(
            new JCanonical.TypeMismatch(new JCanonical.Mismatch.Schema(java)),
            Errors.canonicalError(CanonicalError.TypeMismatch(reason))
          )
        )
    }
  }

  test("a decoder path keeps its first 16 segments and the whole depth") {
    val path = JsonDecoderPath.of((0 until 20).map(i => JsonPathSegment.Index(i.toLong)))
    val java = Errors.jsonDecoderPath(path)
    expect
      .same(20, java.depth)
      .and(
        expect.same(
          (0 until 16).map(i => new JReason.JsonPathSegment.Index(i.toLong): JReason.JsonPathSegment).toVector,
          java.segments.asScala.toVector
        )
      )
  }

  test("every JSON kind maps to its Java constant") {
    expect.same(
      Vector(
        JReason.JsonKind.NULL,
        JReason.JsonKind.BOOLEAN,
        JReason.JsonKind.NUMBER,
        JReason.JsonKind.STRING,
        JReason.JsonKind.ARRAY,
        JReason.JsonKind.OBJECT
      ),
      JsonKind.values.toVector.map(Errors.jsonKind)
    )
  }
}
