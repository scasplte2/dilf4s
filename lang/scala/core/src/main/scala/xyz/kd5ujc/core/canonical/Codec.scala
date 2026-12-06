package xyz.kd5ujc.core.canonical

import cats.syntax.all._

import xyz.kd5ujc.core.canonical.CanonicalValue._
import xyz.kd5ujc.models.codec_errors.CodecMisuse

import scodec.bits.ByteVector

/**
 * Both directions between `A` and the canonical data model, with the same shape constraints: encoding refuses any value
 * the decoder would reject, so a schema-described type can never encode to bytes outside its schema. This is the
 * runtime of the code generated from the CDDL schemas in `shared/schemas`.
 *
 * `encoding` writes a value once the codec's misuse is refused: [[encode]], the only way to encode outside this package,
 * refuses it first, however the codec was built. A plain class, built by [[Codec.apply]]: no product element, extractor
 * or copy exposes `encoding`.
 */
final class Codec[A] private (
  private[canonical] val encoding: A => Either[CanonicalError, CanonicalValue],
  val decoder:                     CanonicalDecoder[A]
) {

  /** The codec's misuse, known from how it was built ([[CanonicalDecoder.misuse]]): both directions refuse it first. */
  def misuse: Option[CodecMisuse] = decoder.misuse

  /** `a` in the canonical data model, the codec's misuse refused first. */
  def encode(a: A): Either[CanonicalError, CanonicalValue] = misuse.fold(encoding(a))(m => Codec.mismatch(SchemaReason.Misuse(m)).asLeft)

  def canonical: Canonical[A] = Canonical.instance(encode)

  def imap[B](to: A => B)(from: B => A): Codec[B] = Codec(b => encoding(from(b)), decoder.map(to))
}

object Codec {

  /** The codec of `encoding` and `decoder`: its [[Codec.encode]] refuses the decoder's misuse before `encoding` runs. */
  def apply[A](encoding: A => Either[CanonicalError, CanonicalValue], decoder: CanonicalDecoder[A]): Codec[A] =
    new Codec(encoding, decoder)

  private[canonical] def mismatch(reason: SchemaReason): CanonicalError = CanonicalError.TypeMismatch(reason)

  /**
   * A codec misused as `how`, from how it was built: it refuses every value, both ways, before reading it. A codec built
   * from a misused part ([[vector]], [[textMap]], [[sizedMatching]], [[Codec.imap]], [[CanonicalDecoder.family]], a
   * [[defer]]red reference, found when the codec is first used) is misused as it is, so no empty array or map hides
   * it; a record's field ([[optionalField]], [[CanonicalDecoder.Fields]]) and a choice's alternative
   * ([[selectAlternative]]) are built as it is encoded or decoded, and their misuse is refused before the field or
   * alternative is looked up.
   */
  def misused[A](how: CodecMisuse): Codec[A] =
    Codec(_ => mismatch(SchemaReason.Misuse(how)).asLeft, CanonicalDecoder.misused(how))

  /** The codec of size bounds other than [[CanonicalDecoder.sizeBounds]]'s. */
  private def boundsMisuse[A]: Codec[A] = misused(CodecMisuse.SchemaSizeBounds)

  /** Any canonical value, unchanged (CDDL `any`). */
  val any: Codec[CanonicalValue] = Codec(_.asRight, (v: CanonicalValue) => v.asRight)

  /**
   * A codec referenced by name and resolved on first use: recursive rules (an expression containing expressions)
   * would otherwise initialise in a cycle.
   */
  def defer[A](codec: => Codec[A]): Codec[A] = {
    lazy val c = codec
    Codec(a => c.encoding(a), CanonicalDecoder.carrying(List(c.decoder))((v: CanonicalValue) => c.decoder.decodeUnchecked(v)))
  }

  val bool: Codec[Boolean] = Codec(b => CBool(b).asRight, CanonicalDecoder.bool)
  val bytes: Codec[ByteVector] = Codec(b => CBytes(b).asRight, CanonicalDecoder.bytes)
  val text: Codec[String] = Codec(s => CanonicalValue.text(s), CanonicalDecoder.text)

  def intRange(lo: Option[BigInt], hi: Option[BigInt]): Codec[BigInt] =
    Codec(
      i =>
        Either
          .cond(
            lo.forall(i >= _) && hi.forall(i <= _),
            i,
            mismatch(SchemaReason.IntegerRange(i.signum < 0, MagnitudeBits.of(i), lo.map(IntegerBound.of), hi.map(IntegerBound.of)))
          )
          .flatMap(CanonicalValue.int),
      CanonicalDecoder.intRange(lo, hi)
    )

  /**
   * CDDL integers follow RFC 8610: `uint` is major type 0 (0..2^64-1), `nint` major type 1 (-2^64..-1), and `int`
   * either. A wider integer must be an explicit range in the schema.
   */
  val UintMax: BigInt = (BigInt(1) << 64) - 1
  val NintMin: BigInt = -(BigInt(1) << 64)

  val uint: Codec[BigInt] = intRange(Some(BigInt(0)), Some(UintMax))
  val nint: Codec[BigInt] = intRange(Some(NintMin), Some(BigInt(-1)))
  val int: Codec[BigInt] = intRange(Some(NintMin), Some(UintMax))

  def intIn(lo: Int, hi: Int): Codec[Int] =
    Codec(
      i =>
        Either
          .cond(
            i >= lo && i <= hi,
            CInt(i),
            mismatch(SchemaReason.IntegerRange(i < 0, MagnitudeBits.of(i.toLong), Some(IntegerBound.of(lo)), Some(IntegerBound.of(hi))))
          ),
      CanonicalDecoder.intIn(lo, hi)
    )

  def longIn(lo: Long, hi: Long): Codec[Long] =
    Codec(
      i =>
        Either
          .cond(
            i >= lo && i <= hi,
            CInt(i),
            mismatch(SchemaReason.IntegerRange(i < 0, MagnitudeBits.of(i), Some(IntegerBound.of(lo)), Some(IntegerBound.of(hi))))
          ),
      CanonicalDecoder.longIn(lo, hi)
    )

  def sizedBytes(lo: Long, hi: Option[Long]): Codec[ByteVector] =
    if (!CanonicalDecoder.sizeBounds(lo, hi)) boundsMisuse
    else
      Codec(
        b =>
          Either
            .cond(b.size >= lo && hi.forall(b.size <= _), CBytes(b), mismatch(SchemaReason.ByteLength(b.size, lo.toInt, hi.map(_.toInt)))),
        CanonicalDecoder.sizedBytes(lo, hi)
      )

  /** Text whose UTF-8 encoding is `lo` to `hi` bytes long (RFC 8610 `.size` on a text string counts bytes). */
  def sizedText(lo: Int, hi: Option[Int]): Codec[String] =
    if (!CanonicalDecoder.sizeBounds(lo.toLong, hi.map(_.toLong))) boundsMisuse
    else
      Codec(
        s =>
          CanonicalValue.text(s).flatMap { t =>
            val n = Utf16.utf8Length(s)
            Either.cond(n >= lo && hi.forall(n <= _), t, mismatch(SchemaReason.TextLength(n, lo, hi)))
          },
        CanonicalDecoder.sizedText(lo, hi)
      )

  /** Exactly the integer `a`; `A` is its singleton type, so the value is fixed by the type. */
  def literalInt[A <: Int & Singleton](a: A): Codec[A] =
    Codec(
      _ => CInt(a).asRight,
      CanonicalDecoder.int.emap(i => Either.cond(i == BigInt(a), a, DecodeReason.IntegerLiteral(a, i.signum < 0, MagnitudeBits.of(i))))
    )

  /** Exactly the text `a`, as its singleton type. */
  def literalText[A <: String & Singleton](a: A): Codec[A] =
    Codec(
      _ => CanonicalValue.text(a),
      CanonicalDecoder.text.emap(t => Either.cond(t == a, a, DecodeReason.TextLiteral(Preview.of(a), Preview.of(t))))
    )

  /** Text matching the whole of `pattern` (CDDL `.regexp`), one of the profile's patterns. */
  def matching(pattern: TextPattern): Codec[String] =
    Codec(
      t => Either.cond(pattern.matches(t), t, mismatch(SchemaReason.PatternMismatch(pattern, Preview.of(t)))).flatMap(CanonicalValue.text),
      CanonicalDecoder.text.emap(t => Either.cond(pattern.matches(t), t, DecodeReason.PatternMismatch(pattern, Preview.of(t))))
    )

  /**
   * Text of `lo` to `hi` UTF-8 bytes matching `pattern` (`(text .size (lo..hi)) .regexp "pattern"`): the size first, so
   * a text past it is refused by its length before the pattern reads it.
   */
  def sizedMatching(pattern: TextPattern, lo: Int, hi: Option[Int]): Codec[String] = {
    val sized = sizedText(lo, hi)
    val matched = matching(pattern)
    sized.misuse.fold(
      Codec[String](
        s => sized.encode(s).flatMap(_ => matched.encode(s)),
        (v: CanonicalValue) => sized.decoder.decode(v).flatMap(_ => matched.decoder.decode(v))
      )
    )(misused)
  }

  /**
   * A preview by its normative fields, `{"head": text, "length": uint}` (conformance.md section 8): decoded only as
   * [[Preview.of]] could have built it ([[Preview.decoded]]), its length at most [[Preview.MaxDecodedLength]].
   */
  val preview: Codec[Preview] =
    Codec(
      p => record(List(field("head", text, p.head), field("length", longIn(0L, Preview.MaxDecodedLength), p.length))),
      CanonicalDecoder.record(Set("head", "length")) { f =>
        for {
          head   <- f.required("head")(using CanonicalDecoder.text)
          length <- f.required("length")(using CanonicalDecoder.longIn(0L, Preview.MaxDecodedLength))
          p      <- Preview.decoded(head, length).leftMap(r => DecodeFailure(Nil, DecodeReason.InvalidPreview(r)))
        } yield p
      }
    )

  /**
   * A map with arbitrary text keys and values of one type (CDDL `{ * text => T }`). Its keys are the caller's, so it is
   * ordered, never hashed: decoded, in the order of the map it is read from; to encode, in any order (the encoding sorts them).
   */
  def textMap[A](value: Codec[A]): Codec[CanonicalEntries[A]] =
    Codec(
      m => m.toList.traverse { case (k, v) => value.encoding(v).map(k -> _) }.flatMap(CanonicalValue.map),
      CanonicalDecoder.carrying(List(value.decoder)) {
        case CMap(entries) =>
          entries.toList.traverse { case (k, v) => value.decoder.decodeUnchecked(v).leftMap(_.atKey(k)).map(k -> _) }
            .map(CanonicalEntries.insertedLike(entries, _))
        case other => DecodeFailure(Nil, DecodeReason.ExpectedType(Vector(ValueKind.Map), ValueKind.of(other))).asLeft
      }
    )

  /** A homogeneous array of `min` to `max` elements: bounds other than [[CanonicalDecoder.sizeBounds]]'s, or a misused element, are its misuse. */
  def vector[A](element: Codec[A], min: Int, max: Option[Int]): Codec[Vector[A]] =
    if (!CanonicalDecoder.sizeBounds(min.toLong, max.map(_.toLong))) boundsMisuse
    else
      Codec(
        xs =>
          if (xs.size < min || max.exists(xs.size > _)) mismatch(SchemaReason.ArrayLength(xs.size.toLong, min, max)).asLeft
          else xs.traverse(element.encoding).flatMap(CanonicalValue.array),
        CanonicalDecoder.vector(min, max)(using element.decoder)
      )

  /** One map entry of an encoded record; `None` (an absent optional field) is omitted, never written as null. */
  def field[A](key: String, codec: Codec[A], value: A): Either[CanonicalError, Option[(String, CanonicalValue)]] =
    codec.encode(value).map(v => Some(key -> v))

  /** [[field]], if present; a misused codec is refused first, so an absent field never hides it. */
  def optionalField[A](key: String, codec: Codec[A], value: Option[A]): Either[CanonicalError, Option[(String, CanonicalValue)]] =
    codec.misuse.fold(value.flatTraverse(field(key, codec, _)))(m => mismatch(SchemaReason.Misuse(m)).asLeft)

  def record(fields: List[Either[CanonicalError, Option[(String, CanonicalValue)]]]): Either[CanonicalError, CanonicalValue] =
    fields.sequence.flatMap(fs => CanonicalValue.map(fs.flatten))

  /**
   * The alternative of a record choice whose key set fits `value`: every required key present and no key outside the
   * alternative. The generator only accepts choices where at most one alternative can fit. A value of a kind the choice
   * has no alternative of is `ExpectedType` with the kinds it has (a map when it has records, a text when it has texts),
   * the same in every SDK.
   */
  def selectAlternative[A](
    value:        CanonicalValue,
    alternatives: List[(Iterable[String], Iterable[String], CanonicalDecoder[A])],
    texts:        List[(String, A)] = Nil
  ): Either[DecodeFailure, A] = {
    val expected = Vector(ValueKind.Map).filter(_ => alternatives.nonEmpty) ++ Vector(ValueKind.Text).filter(_ => texts.nonEmpty)
    def wrongKind[B](other: CanonicalValue): Either[DecodeFailure, B] =
      DecodeFailure(Nil, DecodeReason.ExpectedType(expected, ValueKind.of(other))).asLeft
    // a choice of nothing, or of a misused alternative, is the codec's own fault, refused before the value is read
    val misuse = Option.when(expected.isEmpty)(CodecMisuse.SchemaNames).orElse(alternatives.iterator.flatMap(_._3.misuse).nextOption())
    misuse.fold(chosen(value, alternatives, texts, wrongKind[A]))(m => DecodeFailure(Nil, DecodeReason.Misuse(m)).asLeft)
  }

  /** [[selectAlternative]] of a choice none misused. */
  private def chosen[A](
    value:        CanonicalValue,
    alternatives: List[(Iterable[String], Iterable[String], CanonicalDecoder[A])],
    texts:        List[(String, A)],
    wrongKind:    CanonicalValue => Either[DecodeFailure, A]
  ): Either[DecodeFailure, A] =
    CanonicalDecoder.keysOf(value) match {
      case Some(_) if alternatives.isEmpty => wrongKind(value)
      case None =>
        value match {
          case CText(t) if texts.nonEmpty =>
            texts.collectFirst { case (`t`, a) => a }.toRight(DecodeFailure(Nil, DecodeReason.UnknownTextAlternative(Preview.of(t))))
          case other => wrongKind(other)
        }
      case Some(keys) =>
        // the schema's names are looked up in the value's keys, and the value's keys in the alternative's names (a key
        // set in the same order, where a name listed twice counts once): no caller key is hashed
        alternatives.collectFirst {
          case (required, all, d) if required.forall(k => keys.contains(k)) && keys.iterator.forall(CanonicalKeys.within(keys, all)) => d
        }
          .toRight(DecodeFailure(Nil, DecodeReason.NoMapAlternative(keys.size)))
          .flatMap(_.decode(value))
    }
}
