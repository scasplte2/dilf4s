package xyz.kd5ujc.core.circe

import xyz.kd5ujc.core.canonical.CanonicalError._
import xyz.kd5ujc.core.canonical.CanonicalValue._
import xyz.kd5ujc.core.canonical._
import xyz.kd5ujc.core.vectors.CanonicalVectors
import xyz.kd5ujc.numerics.Ratio

import io.circe.syntax._
import io.circe.{Json, ParsingFailure, parser}
import weaver.SimpleIOSuite
import weaver.scalacheck.Checkers

object CanonicalCirceSuite extends SimpleIOSuite with Checkers {

  private def parse(s: String) = CanonicalJson.parse(s)

  // text through circe's own parser and then the bridge: circe's parse refusal is kept as its own type
  private enum ViaCirce {
    case Unparsed(failure: ParsingFailure)
    case Bridged(result: Either[CanonicalError, CanonicalValue])
  }

  // circe's parser (jawn) refusal, as its typed cause holds it
  private enum JawnCause {
    case Parse(index: Int, line: Int, column: Int)
    case Incomplete
  }

  private def jawnCause(failure: ParsingFailure): Option[JawnCause] = failure.underlying match {
    case e: org.typelevel.jawn.ParseException           => Some(JawnCause.Parse(e.index, e.line, e.col))
    case _: org.typelevel.jawn.IncompleteParseException => Some(JawnCause.Incomplete)
    case _                                              => None
  }

  private def viaCirce(text: String): ViaCirce =
    parser.parse(text).fold(ViaCirce.Unparsed(_), json => ViaCirce.Bridged(CanonicalCirce.fromCirce(json)))

  pureTest("a refused rational is named by its size, never its digits, as render names it") {
    def rational(n: BigInt, d: BigInt) =
      Ratio.of(n, d).fold(e => sys.error(e.toString), r => CanonicalValue.number(r).fold(e => sys.error(e.toString), identity))
    val third = rational(BigInt(1) << 30000, BigInt(3))
    // a rational that wide is no value (CanonicalValue.MaxRationalBits); the widest integer is, and converts
    val huge = xyz.kd5ujc.core.canonical.CanonicalGens.int((BigInt(1) << CanonicalValue.MaxIntegerBits) - 1)
    expect
      .same(Left(NotJsonRepresentable(xyz.kd5ujc.models.codec_errors.NotJson.NonTerminatingRational)), CanonicalCirce.toCirce(third))
      .and(expect.same(Right(Json.fromBigInt(huge.value)), CanonicalCirce.toCirce(huge)))
      .and(
        expect.same(
          CanonicalJson.render(third).map(_ => ()),
          CanonicalCirce.toCirce(third).map(_ => ()).left.map(CanonicalJson.RenderError.Canonical(_))
        )
      )
  }

  pureTest("a number refused for its scale is named by its size, never its digits") {
    val wide = Json.fromBigDecimal(BigDecimal(new java.math.BigDecimal((BigInt(1) << 1000000).bigInteger, 10001)))
    // a converted number has no text: no length or offset; its coefficient is past the digit bound before its scale
    expect.same(Left(InvalidNumber(None, None, Some(NumberBound.Digits(10001L, 10000L)))), CanonicalCirce.fromCirce(wide))
  }

  pureTest("a circe integer of 10,001 digits is refused by its width, before it is rendered") {
    val wide = Json.fromBigInt(BigInt(10).pow(10000))
    // circe keeps an integer's decimal text, which is read as the parser reads it: its length and offset are named
    expect.same(Left(InvalidNumber(Some(10001L), Some(0L), Some(NumberBound.Digits(10001L, 10000L)))), CanonicalCirce.fromCirce(wide))
  }

  pureTest("circe-parsed numbers are read from their source text, exactly as the parser reads them") {
    val numbers = CanonicalVectors.jsonInputs.filter(t => t.headOption.exists(c => c == '-' || c.isDigit))
    // rows circe's own parser refuses never reach the bridge: each is pinned, with circe's typed cause and the parser's
    // refusal of it
    val unparsed: List[(String, (JawnCause, CanonicalError))] = List(
      "01"      -> (JawnCause.Parse(1, 1, 2), InvalidNumber(Some(2L), Some(0L), None)),
      "1."      -> (JawnCause.Incomplete, InvalidNumber(Some(2L), Some(0L), None)),
      "1e"      -> (JawnCause.Incomplete, InvalidNumber(Some(2L), Some(0L), None)),
      "1\u000c" -> (JawnCause.Parse(1, 1, 2), JsonSyntax(1L, JsonSyntaxReason.TrailingContent)),
      "-"       -> (JawnCause.Incomplete, InvalidNumber(Some(1L), Some(0L), None)),
      "1 2"     -> (JawnCause.Parse(2, 1, 3), JsonSyntax(2L, JsonSyntaxReason.TrailingContent))
    )
    val results = numbers.map(t => t -> viaCirce(t))
    val refused = results.collect { case (t, ViaCirce.Unparsed(f)) => t -> jawnCause(f) }
    val bridged = results.collect { case (t, ViaCirce.Bridged(r)) => t -> r }
    val zeroExponent = "0e" + "1" * 10001
    unparsed.map { case (t, (_, refusal)) => expect.same(Left(refusal), parse(t)) }
      .foldLeft(expect.same((65, 6, 59), (numbers.size, refused.size, bridged.size)))(_ and _)
      .and(expect.same(unparsed.map { case (t, (cause, _)) => t -> Some(cause) }, refused))
      .and(bridged.map { case (t, r) => expect.same(parse(t), r) }.reduce(_ and _))
      .and(
        expect.same(
          ViaCirce.Bridged(Left(InvalidNumber(Some(640000L), Some(0L), Some(NumberBound.Digits(640000L, 10000L))))),
          viaCirce("9" * 640000)
        )
      )
      // a zero's 10,001-digit exponent is refused by its digits, as the parser refuses it
      .and(
        expect.same(
          ViaCirce.Bridged(Left(InvalidNumber(Some(10003L), Some(0L), Some(NumberBound.Digits(10001L, 10000L))))),
          viaCirce(zeroExponent)
        )
      )
      .and(expect.same(Left(InvalidNumber(Some(10003L), Some(0L), Some(NumberBound.Digits(10001L, 10000L)))), parse(zeroExponent)))
  }

  test("the circe bridge agrees with the parser") {
    forall(CanonicalGens.jsonValue(4)) { v =>
      expect.same(Right(ViaCirce.Bridged(Right(v))), CanonicalJson.render(v).map(viaCirce))
    }
  }

  test("toCirce is fromCirce's inverse on JSON-representable values") {
    forall(CanonicalGens.jsonValue(4)) { v =>
      expect.same(Right(v), CanonicalCirce.toCirce(v).flatMap(CanonicalCirce.fromCirce(_)))
    }
  }

  pureTest("typed data derives through its circe Encoder") {
    final case class Payment(to: String, amount: BigInt, memo: Option[String])
    implicit val enc: io.circe.Encoder[Payment] = io.circe.generic.semiauto.deriveEncoder[Payment]
    val c = CanonicalCirce.fromEncoder[Payment]
    val withoutMemo = c.canonical(Payment("x", BigInt("9007199254740993"), None))
    val legacyShape = CanonicalCirce.fromCirce(Json.obj("to" -> "x".asJson, "amount" -> BigInt("9007199254740993").asJson))
    expect.same(legacyShape, withoutMemo)
  }

  test("typed data round-trips through the canonical model and its encoding") {
    final case class Note(id: Long, label: String, amount: BigInt, rate: BigDecimal, tags: List[String], parent: Option[Long])
    implicit val enc: io.circe.Encoder[Note] = io.circe.generic.semiauto.deriveEncoder[Note]
    implicit val dec: io.circe.Decoder[Note] = io.circe.generic.semiauto.deriveDecoder[Note]
    val gen = for {
      id     <- org.scalacheck.Gen.long
      label  <- CanonicalGens.text
      amount <- CanonicalGens.bigInt
      rate   <- CanonicalGens.decimal.map(r => BigDecimal(r.toDecimalString.get))
      tags   <- org.scalacheck.Gen.listOf(CanonicalGens.text)
      parent <- org.scalacheck.Gen.option(org.scalacheck.Gen.long)
    } yield Note(id, label, amount, rate, tags, parent)
    implicit val show: cats.Show[Note] = cats.Show.fromToString
    val codec = CanonicalCirce.codec[Note]
    forall(gen) { note =>
      val viaDecode =
        CanonicalCirce
          .fromEncoder[Note]
          .canonical(note)
          .map(xyz.kd5ujc.core.canonical.CanonicalGens.encoded)
          .flatMap(Cbor.decode(_))
          .flatMap(CanonicalCirce.decode[Note])
      val viaCodec =
        codec
          .encode(note)
          .map(xyz.kd5ujc.core.canonical.CanonicalGens.encoded)
          .flatMap(Cbor.decode(_))
          .flatMap(codec.decoder.decode(_))
      expect.same(Right(note), viaDecode).and(expect.same(Right(note), viaCodec))
    }
  }

  pureTest("a circe decoding failure names the value by kind, never by its text (conformance.md §8)") {
    val huge = CanonicalValue.text("x" * (1 << 20)).toOption.get
    val r = CanonicalCirce.decode[Int](huge)
    val rendered = r.left.toOption.fold("")(_.toString)
    expect
      .same(
        Left(
          TypeMismatch(
            // circe's numeric decoders refuse with their type's name as a custom reason
            SchemaReason.JsonDecoderRefusal(JsonDecoderReason.Custom(Preview.of("Int")), Some(JsonDecoderPath.of(Nil)))
          )
        ),
        r
      )
      .and(expect.same("TypeMismatch(JSON decoder refusal: \"Int\" (UTF-8 length 3) at <root>)", rendered))
  }

  pureTest("a value that is not the type is a decoding failure") {
    final case class Point(x: Long, y: Long)
    implicit val dec: io.circe.Decoder[Point] = io.circe.generic.semiauto.deriveDecoder[Point]
    implicit val enc: io.circe.Encoder[Point] = io.circe.generic.semiauto.deriveEncoder[Point]
    val text = CanonicalValue.text("a point").toOption.get
    val refusal =
      TypeMismatch(
        SchemaReason.JsonDecoderRefusal(JsonDecoderReason.WrongType(Preview.of("object"), JsonKind.String), Some(JsonDecoderPath.of(Nil)))
      )
    expect
      .same(Left(refusal), CanonicalCirce.decode[Point](text))
      .and(expect.same(Left(DecodeFailure(Nil, DecodeReason.Canonical(refusal))), CanonicalCirce.codec[Point].decoder.decode(text)))
      .and(
        expect.same(
          Left(NotJsonRepresentable(xyz.kd5ujc.models.codec_errors.NotJson.Bytes)),
          CanonicalCirce.decode[Point](CBytes(scodec.bits.ByteVector(1)))
        )
      )
  }
}
