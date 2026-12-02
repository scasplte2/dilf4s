package xyz.kd5ujc.core.canonical

import xyz.kd5ujc.models.{codec_errors => wire}
import xyz.kd5ujc.test.fixture

import weaver.SimpleIOSuite

/**
 * The generated error families' codecs (conformance.md section 6): a map of the kind's `"kind"` and fields, decoded by its
 * kind first, cheapest first; and the preview's checked decoder (section 8).
 */
object FamilyCodecSuite extends SimpleIOSuite {

  private def txt(s:       String): CanonicalValue = CanonicalValue.text(s).fixture
  private def map(entries: (String, CanonicalValue)*): CanonicalValue = CanonicalValue.map(entries.toList).fixture
  private def int(n:       BigInt): CanonicalValue = CanonicalValue.int(n).fixture

  /** `a` through its codec, canonical CBOR and canonical JSON, and back. */
  private def roundTrips[A](codec: Codec[A], a: A): (Either[Any, A], Either[Any, A]) = {
    val value = codec.encode(a).fixture
    val cbor = Cbor.encode(value).fixture
    val json = CanonicalJson.render(value).fixture
    (
      Cbor.decode(cbor).flatMap(v => codec.decoder.decode(v)),
      CanonicalJson.parse(json).flatMap(v => codec.decoder.decode(v))
    )
  }

  pureTest("a family encodes as a map of its kind and fields, and every kind round trips through CBOR and JSON") {
    val wide: wire.IntegerBound = wire.IntegerBound.Wide(negative = true, 200L)
    val exact: wire.IntegerBound = wire.IntegerBound.Exact((BigInt(1) << 128) - 1)
    val key: wire.CanonicalError = wire.CanonicalError.DuplicateKey(Preview.of("k" * 40))
    val number: wire.CanonicalError = wire.CanonicalError.InvalidNumber(Some(3L), Some(0L), Some(wire.NumberBound.Digits(10L, 5L)))
    val surrogate: wire.CanonicalError = wire.CanonicalError.UnpairedSurrogate
    val expected: wire.DecodeReason =
      wire.DecodeReason.ExpectedType(Vector(wire.ValueKind.Map, wire.ValueKind.Text), wire.ValueKind.Int)
    val refusal: wire.DecodeRefusal =
      wire.DecodeRefusal.Decode(expected, Vector(wire.PathSegment.Key(Preview.of("a")), wire.PathSegment.Index(3L)), 2L)
    expect
      .same(Right("""{"bits":200,"kind":"Wide","negative":true}"""), wire.IntegerBound.codec.encode(wide).flatMap(CanonicalJson.render))
      .and(
        expect.same(
          Right("""{"key":{"head":"kkkkkkkkkkkkkkkkkkkkkkkkkkkkkkkk","length":40},"kind":"DuplicateKey"}"""),
          wire.CanonicalError.codec.encode(key).flatMap(CanonicalJson.render)
        )
      )
      .and(
        expect.same(Right("""{"kind":"UnpairedSurrogate"}"""), wire.CanonicalError.codec.encode(surrogate).flatMap(CanonicalJson.render))
      )
      .and(expect.same((Right(wide), Right(wide)), roundTrips(wire.IntegerBound.codec, wide)))
      .and(expect.same((Right(exact), Right(exact)), roundTrips(wire.IntegerBound.codec, exact)))
      .and(expect.same((Right(key), Right(key)), roundTrips(wire.CanonicalError.codec, key)))
      .and(expect.same((Right(number), Right(number)), roundTrips(wire.CanonicalError.codec, number)))
      .and(expect.same((Right(surrogate), Right(surrogate)), roundTrips(wire.CanonicalError.codec, surrogate)))
      .and(expect.same((Right(expected), Right(expected)), roundTrips(wire.DecodeReason.codec, expected)))
      .and(expect.same((Right(refusal), Right(refusal)), roundTrips(wire.DecodeRefusal.codec, refusal)))
  }

  pureTest("a family is decoded by its kind first: a map, the key, a text, one of the kinds; then the kind's keys and fields") {
    val decode = wire.IntegerBound.codec.decoder.decode
    val kindAt = List(Preview.of("kind"))
    expect
      .same(Left(DecodeFailure(Nil, DecodeReason.ExpectedType(Vector(ValueKind.Map), ValueKind.Text))), decode(txt("Wide")))
      .and(expect.same(Left(DecodeFailure(Nil, DecodeReason.MissingKey(Preview.of("kind")))), decode(map("bits" -> int(1)))))
      .and(
        expect.same(
          Left(DecodeFailure(kindAt, DecodeReason.ExpectedType(Vector(ValueKind.Text), ValueKind.Int))),
          decode(map("kind" -> int(1)))
        )
      )
      .and(
        expect.same(
          Left(DecodeFailure(kindAt, DecodeReason.UnknownTextAlternative(Preview.of("Nope")))),
          decode(map("kind" -> txt("Nope"), "extra" -> int(1)))
        )
      )
      .and(
        expect.same(
          Left(DecodeFailure(Nil, DecodeReason.UnknownKeys(1, Preview.of("extra")))),
          decode(map("kind" -> txt("Wide"), "negative" -> CanonicalValue.CBool(true), "bits" -> int(1), "extra" -> int(1)))
        )
      )
      .and(
        expect.same(
          Left(DecodeFailure(Nil, DecodeReason.MissingKey(Preview.of("bits")))),
          decode(map("kind" -> txt("Wide"), "negative" -> CanonicalValue.CBool(true)))
        )
      )
      .and(
        expect.same(
          Left(
            DecodeFailure(
              List(Preview.of("bits")),
              DecodeReason.IntegerRange(2, Some(IntegerBound.of(0)), Some(IntegerBound.of(Long.MaxValue)))
            )
          ),
          decode(map("kind" -> txt("Wide"), "negative" -> CanonicalValue.CBool(true), "bits" -> int(-3)))
        )
      )
  }

  pureTest("a preview is decoded exactly as Preview.of could have built it, its refusals in order") {
    val e = "é"
    expect
      .same(Right(Preview.of("a" * 40)), Preview.decoded("a" * 32, 40))
      .and(expect.same(Right(Preview.of("a" * 32)), Preview.decoded("a" * 32, 32)))
      .and(expect.same(Right(Preview.of("a" * 31)), Preview.decoded("a" * 31, 31)))
      .and(expect.same(Right(Preview.of(e * 40)), Preview.decoded(e * 32, 80)))
      .and(expect.same(Right(Preview.of("")), Preview.decoded("", 0)))
      .and(expect.same(Left(wire.PreviewRefusal.HeadTooLong), Preview.decoded("a" * 33, 1)))
      .and(expect.same(Left(wire.PreviewRefusal.LengthBelowHead), Preview.decoded("abc", 2)))
      .and(expect.same(Left(wire.PreviewRefusal.LengthBelowHead), Preview.decoded(e * 32, 63)))
      .and(expect.same(Left(wire.PreviewRefusal.HeadNotFull), Preview.decoded("abc", 4)))
      .and(expect.same(Left(wire.PreviewRefusal.HeadNotFull), Preview.decoded("a" * 31, 32)))
  }

  pureTest("the preview codec writes the normative fields, and refuses what Preview.of could not build, or a length past 2^53 - 1") {
    val long = Preview.of("x" * 1000)
    val tooLong = BigInt(1) << 53
    expect
      .same(
        Right("""{"head":"xxxxxxxxxxxxxxxxxxxxxxxxxxxxxxxx","length":1000}"""),
        Codec.preview.encode(long).flatMap(CanonicalJson.render)
      )
      .and(expect.same((Right(long), Right(long)), roundTrips(Codec.preview, long)))
      .and(
        expect.same(
          Left(DecodeFailure(Nil, DecodeReason.InvalidPreview(wire.PreviewRefusal.HeadNotFull))),
          Codec.preview.decoder.decode(map("head" -> txt("abc"), "length" -> int(4)))
        )
      )
      .and(
        expect.same(
          Left(
            DecodeFailure(
              List(Preview.of("length")),
              DecodeReason.IntegerRange(54, Some(IntegerBound.of(0)), Some(IntegerBound.of(tooLong - 1)))
            )
          ),
          Codec.preview.decoder.decode(map("head" -> txt("abc"), "length" -> int(tooLong)))
        )
      )
      .and(expect.same("not a preview: headNotFull", DecodeReason.InvalidPreview(wire.PreviewRefusal.HeadNotFull).message))
  }

  pureTest("a native type projects onto its view through a WireProjection in scope") {
    given WireProjection[CanonicalError, wire.CanonicalError] = {
      case CanonicalError.UnpairedSurrogate => wire.CanonicalError.UnpairedSurrogate
      case _                                => wire.CanonicalError.UnexpectedEnd(0L)
    }
    expect.same(
      wire.CanonicalError.UnpairedSurrogate,
      WireProjection[CanonicalError, wire.CanonicalError].wire(CanonicalError.UnpairedSurrogate)
    )
  }
}
