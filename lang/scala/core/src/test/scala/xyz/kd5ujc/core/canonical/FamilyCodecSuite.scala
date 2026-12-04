package xyz.kd5ujc.core.canonical

import xyz.kd5ujc.models.codec_errors.PathSegment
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
    val key: wire.StateKeyError = wire.StateKeyError.InvalidSegment(Preview.of("k" * 40), 3L)
    val digits: wire.NumberBound = wire.NumberBound.Digits(10L, 5L)
    val indefinite: wire.UnsupportedItem = wire.UnsupportedItem.IndefiniteLength
    val path: wire.JsonDecoderPath =
      wire.JsonDecoderPath.Path(Vector(wire.PathSegment.Key(Preview.of("a")), wire.PathSegment.Index(3L)), 2L)
    val refusal: wire.SchemaReason =
      wire.SchemaReason.JsonDecoderRefusal(wire.JsonDecoderReason.WrongType(Preview.of("Int"), wire.JsonKind.Text), path)
    expect
      .same(Right("""{"bits":200,"kind":"Wide","negative":true}"""), wire.IntegerBound.codec.encode(wide).flatMap(CanonicalJson.render))
      .and(
        expect.same(
          Right("""{"key":{"head":"kkkkkkkkkkkkkkkkkkkkkkkkkkkkkkkk","length":40},"kind":"InvalidSegment","segment":3}"""),
          wire.StateKeyError.codec.encode(key).flatMap(CanonicalJson.render)
        )
      )
      .and(
        expect.same(Right("""{"kind":"IndefiniteLength"}"""), wire.UnsupportedItem.codec.encode(indefinite).flatMap(CanonicalJson.render))
      )
      .and(
        expect.same(
          Right(
            """{"kind":"JsonDecoderRefusal","path":{"depth":2,"kind":"Path","segments":[{"key":{"head":"a","length":1},"kind":"Key"},""" +
            """{"index":3,"kind":"Index"}]},"reason":{"actual":"string","expected":{"head":"Int","length":3},"kind":"WrongType"}}"""
          ),
          wire.SchemaReason.codec.encode(refusal).flatMap(CanonicalJson.render)
        )
      )
      .and(expect.same((Right(wide), Right(wide)), roundTrips(wire.IntegerBound.codec, wide)))
      .and(expect.same((Right(exact), Right(exact)), roundTrips(wire.IntegerBound.codec, exact)))
      .and(expect.same((Right(key), Right(key)), roundTrips(wire.StateKeyError.codec, key)))
      .and(expect.same((Right(digits), Right(digits)), roundTrips(wire.NumberBound.codec, digits)))
      .and(expect.same((Right(indefinite), Right(indefinite)), roundTrips(wire.UnsupportedItem.codec, indefinite)))
      .and(expect.same((Right(refusal), Right(refusal)), roundTrips(wire.SchemaReason.codec, refusal)))
  }

  pureTest("a bounded array in a family is refused past its bounds, encoding and decoding") {
    val seventeen = Vector.tabulate(17)(i => wire.PathSegment.Index(i.toLong))
    val path: wire.JsonDecoderPath = wire.JsonDecoderPath.Path(seventeen, 17L)
    val encoded = map(
      "kind"     -> txt("Path"),
      "segments" -> CanonicalValue.array(seventeen.map(s => wire.PathSegment.codec.encode(s).fixture)).fixture,
      "depth"    -> int(17)
    )
    expect
      .same(Left(CanonicalError.TypeMismatch(SchemaReason.ArrayLength(17, 0, Some(16)))), wire.JsonDecoderPath.codec.encode(path))
      .and(
        expect.same(
          Left(DecodeFailure(List(PathSegment.Key(Preview.of("segments"))), DecodeReason.ArrayLength(17, 0, Some(16)))),
          wire.JsonDecoderPath.codec.decoder.decode(encoded)
        )
      )
  }

  pureTest("an enumeration refuses an integer of any width that is no case as UnknownEnumInteger, by its bit length") {
    expect
      .same(
        Left(DecodeFailure(Nil, DecodeReason.UnknownEnumInteger(Preview.of("TrieChildren"), false, 65))),
        xyz.kd5ujc.models.trie.TrieChildren.codec.decoder.decode(int(BigInt(1) << 64))
      )
      .and(
        expect.same(
          Left(DecodeFailure(Nil, DecodeReason.UnknownEnumInteger(Preview.of("TrieChildren"), false, 3))),
          xyz.kd5ujc.models.trie.TrieChildren.codec.decoder.decode(int(7))
        )
      )
  }

  pureTest("a family is decoded by its kind first: a map, the key, a text, one of the kinds; then the kind's keys and fields") {
    val decode = wire.IntegerBound.codec.decoder.decode
    val kindAt = List(PathSegment.Key(Preview.of("kind")))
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
              List(PathSegment.Key(Preview.of("bits"))),
              DecodeReason.IntegerRange(false, 2, Some(IntegerBound.of(129)), Some(IntegerBound.of(Long.MaxValue)))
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
              List(PathSegment.Key(Preview.of("length"))),
              DecodeReason.IntegerRange(false, 54, Some(IntegerBound.of(0)), Some(IntegerBound.of(tooLong - 1)))
            )
          ),
          Codec.preview.decoder.decode(map("head" -> txt("abc"), "length" -> int(tooLong)))
        )
      )
      .and(expect.same("not a preview: headNotFull", DecodeReason.InvalidPreview(wire.PreviewRefusal.HeadNotFull).message))
  }

  pureTest("a choice given a kind it has no alternative of names the kinds it has, the same in every SDK") {
    val pattern = map("kind" -> txt("PatternMismatch"), "pattern" -> CanonicalValue.CBool(true))
    expect
      .same(
        Left(
          DecodeFailure(List(PathSegment.Key(Preview.of("pattern"))), DecodeReason.ExpectedType(Vector(ValueKind.Text), ValueKind.Bool))
        ),
        wire.SchemaReason.codec.decoder.decode(pattern)
      )
      .and(
        expect.same(
          Left(DecodeFailure(Nil, DecodeReason.ExpectedType(Vector(ValueKind.Text), ValueKind.Map))),
          wire.ProfilePattern.codec.decoder.decode(map("a" -> int(1)))
        )
      )
      .and(
        expect.same(
          Left(DecodeFailure(Nil, DecodeReason.ExpectedType(Vector(ValueKind.Map), ValueKind.Text))),
          xyz.kd5ujc.models.refusal_vectors.RefusalMode.codec.decoder.decode(txt("fixed"))
        )
      )
      .and(
        expect.same(
          Left(DecodeFailure(Nil, DecodeReason.UnknownTextAlternative(Preview.of("hex")))),
          wire.ProfilePattern.codec.decoder.decode(txt("hex"))
        )
      )
      .and(
        expect.same(
          Left(DecodeFailure(Nil, DecodeReason.Misuse(wire.CodecMisuse.SchemaNames))),
          Codec.selectAlternative[Int](txt("a"), Nil, Nil)
        )
      )
  }

  pureTest("a choice of nothing names no names, and a family of no kinds has no cases: the same tags in every SDK") {
    val values = List(CanonicalValue.CNull, CanonicalValue.CBool(true), txt("a"), int(1), map("kind" -> txt("A")))
    values.foldLeft(success) { (acc, v) =>
      acc
        .and(
          expect
            .same(Left(DecodeFailure(Nil, DecodeReason.Misuse(wire.CodecMisuse.SchemaNames))), Codec.selectAlternative[Int](v, Nil, Nil))
        )
        .and(
          expect.same(Left(DecodeFailure(Nil, DecodeReason.Misuse(wire.CodecMisuse.SchemaCases))), CanonicalDecoder.family[Int]().decode(v))
        )
    }
  }

  pureTest("a wide end is wider than 128 bits on the wire too") {
    val at128 = map("kind" -> txt("Wide"), "negative" -> CanonicalValue.CBool(false), "bits" -> int(128))
    val at129 = map("kind" -> txt("Wide"), "negative" -> CanonicalValue.CBool(false), "bits" -> int(129))
    expect
      .same(
        Left(
          DecodeFailure(
            List(PathSegment.Key(Preview.of("bits"))),
            DecodeReason.IntegerRange(false, 8, Some(IntegerBound.of(129)), Some(IntegerBound.of(Long.MaxValue)))
          )
        ),
        wire.IntegerBound.codec.decoder.decode(at128)
      )
      .and(expect.same(Right(wire.IntegerBound.Wide(negative = false, 129L)), wire.IntegerBound.codec.decoder.decode(at129)))
  }

  /** A closed native type of the test's own, projected case by case: no case falls into another's projection. */
  private enum Bound {
    case Small(value: BigInt)
    case Huge(negative: Boolean, bits: Long)
  }

  pureTest("a native type projects onto its view through a WireProjection in scope, case by case") {
    given WireProjection[Bound, wire.IntegerBound] = {
      case Bound.Small(value)         => wire.IntegerBound.Exact(value)
      case Bound.Huge(negative, bits) => wire.IntegerBound.Wide(negative, bits)
    }
    val project = WireProjection[Bound, wire.IntegerBound]
    expect
      .same(wire.IntegerBound.Exact(BigInt(7)), project.wire(Bound.Small(BigInt(7))))
      .and(expect.same(wire.IntegerBound.Wide(negative = true, 200L), project.wire(Bound.Huge(negative = true, 200L))))
  }
}
