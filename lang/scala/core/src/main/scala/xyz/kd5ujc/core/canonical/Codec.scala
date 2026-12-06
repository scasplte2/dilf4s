package xyz.kd5ujc.core.canonical

import cats.Eval
import cats.data.EitherT
import cats.syntax.all._

import xyz.kd5ujc.core.canonical.CanonicalValue._
import xyz.kd5ujc.models.codec_errors.CodecMisuse

import scodec.bits.ByteVector

/**
 * Both directions between `A` and the canonical data model, with the same shape constraints: encoding refuses any value
 * the decoder would reject, so a schema-described type can never encode to bytes outside its schema. This is the
 * runtime of the code generated from the CDDL schemas in `shared/schemas`.
 *
 * `encoding` writes a value at a nesting level once the codec's misuse is refused: [[encode]] and [[encodeAt]], the only
 * ways to encode outside this package, refuse it first, however the codec was built. A plain class, built by
 * [[Codec.apply]] or [[Codec.leveled]]: no product element, extractor or copy exposes `encoding`.
 */
final class Codec[A] private (
  private[canonical] val encoding: (A, Codec.Level) => Codec.Encoded,
  val decoder:                     CanonicalDecoder[A]
) {

  /** The codec's misuse, known from how it was built ([[CanonicalDecoder.misuse]]): both directions refuse it first. */
  def misuse: Option[CodecMisuse] = decoder.misuse

  /** `a` in the canonical data model, the codec's misuse refused first: [[encodeAt]] at the root, run. */
  def encode(a: A): Either[CanonicalError, CanonicalValue] = encodeAt(a, Codec.Level.Root).value.value

  /**
   * The encoding of a value at nesting level `level`, the codec's misuse refused first, to run ([[Codec.Encoded]]): a
   * container refuses to open past [[CanonicalValue.MaxDepth]] before it encodes a child ([[Codec.nested]]), so a model
   * nested past it, however deep a caller built it, is `DepthExceeded`, and its children are encoded as the encoding
   * runs, never on the host's stack (conformance.md section 4). A codec built with [[Codec.apply]] takes no level.
   *
   * [[Codec.Level]] is opaque to Scala, which reaches a level only through [[Codec.Level.Root]] and [[Codec.nested]].
   * Java sees an `int`: a negative level it passes is not refused at the bound by [[Codec.nested]], and a value past
   * [[CanonicalValue.MaxDepth]] is then refused by [[CanonicalValue.array]] or [[CanonicalValue.map]] as it is built.
   */
  def encodeAt(a: A, level: Codec.Level): Codec.Encoded =
    misuse match {
      case None    => deferred(a, level)
      case Some(m) => EitherT.leftT(Codec.mismatch(SchemaReason.Misuse(m)))
    }

  /**
   * The encoding of `a` at `level` as a step of the encoding's own stack, its misuse refused already by the codec that
   * carries this one ([[imap]], [[Codec.defer]], [[Codec.vector]], [[Codec.textMap]]), whose misuse is the first its
   * parts reach: so each misuse is found once, not again a level down.
   */
  private def deferred(a: A, level: Codec.Level): Codec.Encoded = EitherT(Eval.defer(encoding(a, level).value))

  def canonical: Canonical[A] = Canonical.instance(encode)

  /** This codec through `to` and `from`: its misuse, refused by the mapped codec's [[encodeAt]], and a deferred step. */
  def imap[B](to: A => B)(from: B => A): Codec[B] = Codec.leveled((b, level) => deferred(from(b), level), decoder.map(to))
}

object Codec {

  /**
   * The codec of `encoding` and `decoder`: its [[Codec.encode]] refuses the decoder's misuse before `encoding` runs.
   * `encoding` takes no level: a scalar's, or one that encodes a value whole. A codec of a type that holds its own kind
   * is built with [[leveled]], so its children are encoded one level down.
   */
  def apply[A](encoding: A => Either[CanonicalError, CanonicalValue], decoder: CanonicalDecoder[A]): Codec[A] =
    new Codec((a, _) => EitherT.fromEither(encoding(a)), decoder)

  /** [[apply]], with an `encoding` given the value's nesting level, which it passes on, through [[nested]], to its children. */
  def leveled[A](encoding: (A, Level) => Encoded, decoder: CanonicalDecoder[A]): Codec[A] =
    new Codec(encoding, decoder)

  /**
   * An encoding, run on a stack of its own ([[cats.Eval]]): a container's children are encoded as it runs, each when it
   * is reached, never as the container's encoding is built, so a model holding itself takes no host stack per level.
   */
  type Encoded = EitherT[Eval, CanonicalError, CanonicalValue]

  /** One entry of a record's map, as [[Encoded]]: absent (`None`) for an absent optional field. */
  type Entry = EitherT[Eval, CanonicalError, Option[(String, CanonicalValue)]]

  /**
   * A value's nesting level as it is encoded: the root's, or one inside a container that fits ([[nested]]). Opaque, so
   * no caller can start an encoding below the root and nest past the limit unchecked.
   */
  opaque type Level = Int

  object Level {

    /** The root's level, 0. */
    val Root: Level = 0
  }

  /**
   * The level inside a container at `level`, if a container fits there: `DepthExceeded` at
   * [[CanonicalValue.MaxDepth]], before the container encodes any child (Rust's `nested`, Go's `Nested`).
   */
  def nested(level: Level): Either[CanonicalError, Level] =
    Either.cond(level < CanonicalValue.MaxDepth, level + 1, CanonicalError.DepthExceeded(CanonicalValue.MaxDepth))

  /** [[nested]], then `inside` at the level inside: what a container encodes once it fits. */
  private def inside[B](level: Level)(encode: Level => EitherT[Eval, CanonicalError, B]): EitherT[Eval, CanonicalError, B] =
    EitherT.fromEither[Eval](nested(level)).flatMap(encode)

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
    leveled(
      (a, level) => c.deferred(a, level),
      CanonicalDecoder.carrying(List(c.decoder))(v => c.decoder.decodeUnchecked(v))
    )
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
    leveled(
      (p, level) =>
        record(level)(inner =>
          List(field("head", text, p.head, inner), field("length", longIn(0L, Preview.MaxDecodedLength), p.length, inner))
        ),
      CanonicalDecoder.record(Set("head", "length")) { f =>
        for {
          head   <- f.required("head")(using CanonicalDecoder.text)
          length <- f.required("length")(using CanonicalDecoder.longIn(0L, Preview.MaxDecodedLength))
          p      <- CanonicalDecoder.lifted(Preview.decoded(head, length).leftMap(r => DecodeFailure(Nil, DecodeReason.InvalidPreview(r))))
        } yield p
      }
    )

  /**
   * A map with arbitrary text keys and values of one type (CDDL `{ * text => T }`). Its keys are the caller's, so it is
   * ordered, never hashed: decoded, in the order of the map it is read from; to encode, in any order (the encoding sorts them).
   */
  def textMap[A](value: Codec[A]): Codec[CanonicalEntries[A]] =
    leveled(
      (m, level) =>
        inside(level)(inner => m.toList.traverse { case (k, v) => value.deferred(v, inner).map(k -> _) }).subflatMap(CanonicalValue.map),
      CanonicalDecoder.carrying(List(value.decoder)) {
        case CMap(entries) =>
          CanonicalDecoder
            .each(entries.toVector) { case ((k, v), _) => value.decoder.decodeUnchecked(v).leftMap(_.atKey(k)).map(k -> _) }
            .map(CanonicalEntries.insertedLike(entries, _))
        case other => CanonicalDecoder.failed(DecodeFailure(Nil, DecodeReason.ExpectedType(Vector(ValueKind.Map), ValueKind.of(other))))
      }
    )

  /**
   * A homogeneous array of `min` to `max` elements: bounds other than [[CanonicalDecoder.sizeBounds]]'s, or a misused
   * element, are its misuse. Its level is checked before its length, as Rust and Go check them.
   */
  def vector[A](element: Codec[A], min: Int, max: Option[Int]): Codec[Vector[A]] =
    if (!CanonicalDecoder.sizeBounds(min.toLong, max.map(_.toLong))) boundsMisuse
    else
      leveled(
        (xs, level) =>
          inside(level) { inner =>
            if (xs.size < min || max.exists(xs.size > _)) EitherT.leftT(mismatch(SchemaReason.ArrayLength(xs.size.toLong, min, max)))
            else xs.traverse(element.deferred(_, inner)).subflatMap(CanonicalValue.array)
          },
        CanonicalDecoder.vector(min, max)(using element.decoder)
      )

  /**
   * One map entry of an encoded record, its value at `level` (the record's [[nested]] level); `None` (an absent optional
   * field) is omitted, never written as null.
   */
  def field[A](key: String, codec: Codec[A], value: A, level: Level): Entry =
    codec.encodeAt(value, level).map(v => Some(key -> v))

  /** [[field]], if present; a misused codec is refused first, so an absent field never hides it. */
  def optionalField[A](
    key:   String,
    codec: Codec[A],
    value: Option[A],
    level: Level
  ): Entry =
    codec.misuse match {
      case None    => value.fold[Entry](EitherT.rightT(None))(field(key, codec, _, level))
      case Some(m) => EitherT.leftT(mismatch(SchemaReason.Misuse(m)))
    }

  /**
   * The map of a record at `level`: [[nested]] first, so a record past the depth limit is refused before `fields`
   * encodes any entry, each at the level inside it.
   */
  def record(level: Level)(fields: Level => List[Entry]): Encoded =
    inside(level)(inner => fields(inner).sequence).subflatMap(fs => CanonicalValue.map(fs.flatten))

  /**
   * The decoder of a choice of records and texts: the alternative of a record choice whose key set fits a value, every
   * required key present and no key outside the alternative, or the text alternative a text names. The generator only
   * accepts choices where at most one alternative can fit. A value of a kind the choice has no alternative of is
   * `ExpectedType` with the kinds it has (a map when it has records, a text when it has texts), the same in every SDK.
   * The alternatives are listed on first use, once construction is over (a choice of records that hold it), and the
   * one chosen is read as a step of the decoding's own stack ([[CanonicalDecoder.Decoded]]).
   */
  def choice[A](
    alternatives: => List[(Iterable[String], Iterable[String], CanonicalDecoder[A])],
    texts:        => List[(String, A)] = Nil
  ): CanonicalDecoder[A] = {
    lazy val records = alternatives
    lazy val named = texts
    CanonicalDecoder.stepped(selected(_, records, named))
  }

  /** The alternative of `value` among `alternatives` and `texts` ([[choice]]), decoded. */
  def selectAlternative[A](
    value:        CanonicalValue,
    alternatives: List[(Iterable[String], Iterable[String], CanonicalDecoder[A])],
    texts:        List[(String, A)] = Nil
  ): Either[DecodeFailure, A] = choice(alternatives, texts).decode(value)

  /** [[choice]]'s step: its misuse first, then the alternative `value` names. */
  private def selected[A](
    value:        CanonicalValue,
    alternatives: List[(Iterable[String], Iterable[String], CanonicalDecoder[A])],
    texts:        List[(String, A)]
  ): CanonicalDecoder.Decoded[A] = {
    val expected = Vector(ValueKind.Map).filter(_ => alternatives.nonEmpty) ++ Vector(ValueKind.Text).filter(_ => texts.nonEmpty)
    def wrongKind[B](other: CanonicalValue): CanonicalDecoder.Decoded[B] =
      CanonicalDecoder.failed(DecodeFailure(Nil, DecodeReason.ExpectedType(expected, ValueKind.of(other))))
    // a choice of nothing, or of a misused alternative, is the codec's own fault, refused before the value is read
    val misuse = Option.when(expected.isEmpty)(CodecMisuse.SchemaNames).orElse(alternatives.iterator.flatMap(_._3.misuse).nextOption())
    misuse.fold(chosen(value, alternatives, texts, wrongKind[A]))(m => CanonicalDecoder.failed(DecodeFailure(Nil, DecodeReason.Misuse(m))))
  }

  /** [[selected]] of a choice none misused. */
  private def chosen[A](
    value:        CanonicalValue,
    alternatives: List[(Iterable[String], Iterable[String], CanonicalDecoder[A])],
    texts:        List[(String, A)],
    wrongKind:    CanonicalValue => CanonicalDecoder.Decoded[A]
  ): CanonicalDecoder.Decoded[A] =
    CanonicalDecoder.keysOf(value) match {
      case Some(_) if alternatives.isEmpty => wrongKind(value)
      case None =>
        value match {
          case CText(t) if texts.nonEmpty =>
            CanonicalDecoder.lifted(
              texts.collectFirst { case (`t`, a) => a }.toRight(DecodeFailure(Nil, DecodeReason.UnknownTextAlternative(Preview.of(t))))
            )
          case other => wrongKind(other)
        }
      case Some(keys) =>
        // the schema's names are looked up in the value's keys, and the value's keys in the alternative's names (a key
        // set in the same order, where a name listed twice counts once): no caller key is hashed
        alternatives.collectFirst {
          case (required, all, d) if required.forall(k => keys.contains(k)) && keys.iterator.forall(CanonicalKeys.within(keys, all)) => d
        }
          .fold(CanonicalDecoder.failed[A](DecodeFailure(Nil, DecodeReason.NoMapAlternative(keys.size))))(_.decoding(value))
    }
}
