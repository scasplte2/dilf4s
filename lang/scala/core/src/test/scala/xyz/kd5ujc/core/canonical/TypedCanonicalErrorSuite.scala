package xyz.kd5ujc.core.canonical

import scala.compiletime.testing.{ErrorKind, typeCheckErrors}
import scala.compiletime.{erasedValue, summonFrom}
import scala.deriving.Mirror

import scodec.bits.ByteVector
import weaver.FunSuite

object TypedCanonicalErrorSuite extends FunSuite {
  private inline def typedField[T]: Boolean = inline erasedValue[T] match {
    case _: String                                                                                                        => false
    case _: Int | _: Long | _: BigInt | _: Preview                                                                        => true
    case _: Throwable                                                                                                     => true
    case _: SchemaReason | _: JsonSyntaxReason | _: NonCanonicalReason | _: NotJson | _: NumberBound | _: UnsupportedItem => true
    case _: Option[t]                                                                                                     => typedField[t]
    case _: List[t]                                                                                                       => typedField[t]
    case _: Vector[t]                                                                                                     => typedField[t]
    case _ =>
      summonFrom {
        case m: Mirror.ProductOf[T] => typedFields[m.MirroredElemTypes]
        case m: Mirror.SumOf[T]     => typedCases[m.MirroredElemTypes]
        case _                      => false
      }
  }

  private inline def typedFields[T <: Tuple]: Boolean = inline erasedValue[T] match {
    case _: EmptyTuple => true
    case _: (h *: t)   => typedField[h] && typedFields[t]
  }

  private inline def typedProduct[T]: Boolean = summonFrom {
    case m: Mirror.ProductOf[T] => typedFields[m.MirroredElemTypes]
  }

  private inline def typedCases[T <: Tuple]: Boolean = inline erasedValue[T] match {
    case _: EmptyTuple              => true
    case _: (a *: b *: c *: d *: t) => typedProduct[a] && typedProduct[b] && typedProduct[c] && typedProduct[d] && typedCases[t]
    case _: (h *: t)                => typedProduct[h] && typedCases[t]
  }

  private inline def typedPayloads[T](using m: Mirror.SumOf[T]): Boolean = typedCases[m.MirroredElemTypes]

  test("canonical errors and every nested reason carry typed payloads") {
    expect(typedPayloads[CanonicalError], "canonical error payloads")
      .and(expect(typedPayloads[SchemaReason], "schema reason payloads"))
      .and(expect(typedPayloads[JsonSyntaxReason], "JSON syntax reasons"))
      .and(expect(typedPayloads[NonCanonicalReason], "canonicality reasons"))
      .and(expect(typedPayloads[NotJson], "JSON representation reasons"))
      .and(expect(typedPayloads[NumberBound], "number bounds"))
      .and(expect(typedPayloads[UnsupportedItem], "unsupported CBOR items"))
      .and(expect.same(false, typedField[String]))
      .and(expect.same(false, typedField[Option[String]]))
      .and(expect.same(false, typedField[List[String]]))
      .and(expect.same(false, typedField[Vector[String]]))
      .and(expect.same(false, typedField[(Int, String)]))
      .and(expect.same(false, typedField[Any]))
      .and(expect.same(true, typedField[(Long, Preview)]))
  }

  test("string mismatch constructors fail, with a positive constructor control") {
    val accepted = typeCheckErrors("import xyz.kd5ujc.core.canonical.*; CanonicalError.TypeMismatch(SchemaReason.ArraySize(0, 1, None))")
    val rejected = typeCheckErrors("""xyz.kd5ujc.core.canonical.CanonicalError.TypeMismatch("bad")""")
    val legacy = typeCheckErrors("""xyz.kd5ujc.models.codec_errors.CanonicalError.TypeMismatch("bad")""")
    expect
      .same(List.empty, accepted)
      .and(expect.same(List(ErrorKind.Typer), rejected.map(_.kind)))
      .and(expect.same(List(ErrorKind.Typer), legacy.map(_.kind)))
  }

  test("schema refusals retain exact range and size bounds") {
    val cases: Vector[(Either[CanonicalError, CanonicalValue], SchemaReason)] = Vector(
      Codec.intRange(Some(BigInt(0)), Some(BigInt(7))).encode(BigInt(8)) -> SchemaReason.IntegerRange(4, Some(BigInt(0)), Some(BigInt(7))),
      Codec.intIn(0, 12).encode(13)                                      -> SchemaReason.BoundedIntegerRange(13, 0, 12),
      Codec.longIn(0, 12).encode(-1)                                     -> SchemaReason.BoundedIntegerRange(-1, 0, 12),
      Codec.sizedBytes(2, Some(4)).encode(ByteVector.empty)              -> SchemaReason.ByteSize(0, 2, Some(4)),
      Codec.sizedText(2, Some(4)).encode("éé€")                          -> SchemaReason.TextSize(7, 2, Some(4)),
      Codec.vector(Codec.bool, 1, Some(2)).encode(Vector.empty)          -> SchemaReason.ArraySize(0, 1, Some(2)),
      Codec.matching("[a-z]+".r).encode("123")                           -> SchemaReason.PatternMismatch(Preview.of("[a-z]+"))
    )
    cases.foldLeft(expect.same(7, cases.size)) {
      case (acc, (actual, expected)) =>
        acc.and(expect.same(Left(CanonicalError.TypeMismatch(expected)), actual))
    }
  }

  test("foreign decoder exceptions remain intact while canonical rendering is bounded") {
    val original = new IllegalArgumentException("x" * (1 << 20))
    val reason: SchemaReason.DecoderFailure = SchemaReason.DecoderFailure(original)
    val error = CanonicalError.TypeMismatch(reason)
    expect.same("decoder failure: \"xxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxx\"… (UTF-8 length 1048576)", reason.message)
      .and(expect.same(true, reason.cause eq original))
      .and(expect.same(s"TypeMismatch(${reason.message})", error.toString))
  }

  test("schema and canonical validation retain their refusal precedence") {
    val huge = BigInt(1) << CanonicalValue.MaxIntegerBits
    expect
      .same(
        Left(CanonicalError.TypeMismatch(SchemaReason.IntegerRange(huge.bitLength, Some(BigInt(0)), Some(BigInt(7))))),
        Codec.intRange(Some(BigInt(0)), Some(BigInt(7))).encode(huge)
      )
      .and(expect.same(Left(CanonicalError.IntegerTooWide(CanonicalValue.MaxIntegerBits.toLong)), Codec.intRange(None, None).encode(huge)))
      .and(expect.same(Left(CanonicalError.UnpairedSurrogate), Codec.sizedText(2, Some(4)).encode("\ud800")))
      .and(
        expect.same(
          Left(CanonicalError.TypeMismatch(SchemaReason.PatternMismatch(Preview.of("[a-z]+")))),
          Codec.matching("[a-z]+".r).encode("\ud800")
        )
      )
  }
}
