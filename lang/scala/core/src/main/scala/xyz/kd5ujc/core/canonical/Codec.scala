package xyz.kd5ujc.core.canonical

import cats.Eval
import cats.data.{EitherT, StateT}
import cats.syntax.all._

import xyz.kd5ujc.core.canonical.CanonicalValue._
import xyz.kd5ujc.models.codec_errors.CodecMisuse

import scodec.bits.ByteVector

/**
 * Both directions between `A` and the canonical data model, with the same shape constraints: encoding refuses any value
 * the decoder would reject, so a schema-described type can never encode to bytes outside its schema. This is the
 * runtime of the code generated from the CDDL schemas in `shared/schemas`.
 *
 * `encoding` writes a value at a nesting level and within a weight budget once the codec's misuse is refused:
 * [[encode]], [[encodeWithin]] and [[encodeAt]], the only ways to encode outside this package, refuse it first, however
 * the codec was built. A plain class, built by [[Codec.apply]] or [[Codec.leveled]]: no product element, extractor or
 * copy exposes `encoding`.
 */
final class Codec[A] private (
  private[canonical] val encoding: (A, Codec.Level) => Codec.Encoded,
  val decoder:                     CanonicalDecoder[A]
) {

  /** The codec's misuse, known from how it was built ([[CanonicalDecoder.misuse]]): both directions refuse it first. */
  def misuse: Option[CodecMisuse] = decoder.misuse

  /** `a` in the canonical data model, within [[Codec.DefaultEncodingWeight]] ([[encodeWithin]]). */
  def encode(a: A): Either[Codec.Refusal, CanonicalValue] = encodeWithin(a, Codec.DefaultEncodingWeight)

  /**
   * `a` in the canonical data model, if its value weighs at most `maxWeight` ([[CanonicalValue.weight]],
   * canonical-encoding.md section 2): the codec's misuse refused first, then `a` encoded from the root of an encoding of
   * that budget ([[Codec.Level.root]]), every node its value keeps charged as it is built, so a value heavier than the
   * budget is `TooLarge`, its limit the budget as applied, before more than the budget is built. A budget of 0 is 0,
   * which no value fits; one below 0 is 0; one past [[Cbor.MaxEncodedBytes]] is that ceiling.
   */
  def encodeWithin(a: A, maxWeight: Long): Either[Codec.Refusal, CanonicalValue] =
    misuse match {
      case None    => Codec.rooted(maxWeight)(deferred(a, _))
      case Some(m) => Codec.mismatch(SchemaReason.Misuse(m)).asLeft
    }

  /**
   * The encoding of a value at `level` (its nesting level and its encode's budget), the codec's misuse refused first, to
   * run ([[Codec.Encoded]]): a container refuses to open past [[CanonicalValue.MaxDepth]] before it encodes a child
   * ([[Codec.nested]]), so a model nested past it, however deep a caller built it, is `DepthExceeded`, and its children
   * are encoded as the encoding runs, never on the host's stack (conformance.md section 4). A codec built with
   * [[Codec.apply]] takes no level: it builds its value whole, which is then charged.
   *
   * [[Codec.Level]] is opaque, reached only through [[Codec.Level.root]] and [[Codec.nested]].
   */
  def encodeAt(a: A, level: Codec.Level): Codec.Encoded =
    misuse match {
      case None    => deferred(a, level)
      case Some(m) => Codec.misuseRefused(m)
    }

  /**
   * The encoding of `a` at `level` as a step of the encoding's own stack, its misuse refused already by the codec that
   * carries this one ([[imap]], [[Codec.defer]], [[Codec.vector]], [[Codec.textMap]]), whose misuse is the first its
   * parts reach: so each misuse is found once, not again a level down.
   */
  private def deferred(a: A, level: Codec.Level): Codec.Encoded = Codec.stepped(encoding, a, level)

  def canonical: Canonical[A] = Canonical.instance(encode)

  /** This codec through `to` and `from`: its misuse, refused by the mapped codec's [[encodeAt]], and a deferred step. */
  def imap[B](to: A => B)(from: B => A): Codec[B] = Codec.leveled((b, level) => deferred(from(b), level), decoder.map(to))
}

object Codec {

  /**
   * The codec of `encoding` and `decoder`: its [[Codec.encode]] refuses the decoder's misuse before `encoding` runs.
   * `encoding` takes no level: a scalar's, or one that builds a value whole, which is charged its weight once it is
   * built (a null by its container, which keeps or drops it). A codec of a type that holds its own kind is built with
   * [[leveled]], so its children are encoded one level down.
   */
  def apply[A](encoding: A => Either[CanonicalError, CanonicalValue], decoder: CanonicalDecoder[A]): Codec[A] =
    new Codec((a, _) => lifted(encoding(a)).flatMap(leaf), decoder)

  /**
   * [[apply]], with an `encoding` given the value's level, which it passes on, through [[nested]], to its children. An
   * encoding is opaque ([[Encoded]]), built only from the codecs' own steps ([[Codec.encodeAt]], [[field]],
   * [[record]]), each of which charges what it builds: so no caller's encoding sees the tally, replaces it, or builds a
   * value that is not charged.
   */
  def leveled[A](encoding: (A, Level) => Encoded, decoder: CanonicalDecoder[A]): Codec[A] =
    new Codec(encoding, decoder)

  /**
   * Why a typed encoder refused a value (Rust's `ToCborError`): outside its schema or the data model
   * ([[CanonicalError]]), or past its weight budget ([[Cbor.TooLarge]], its limit the budget as applied).
   */
  type Refusal = CanonicalError | Cbor.TooLarge

  /**
   * The weight budget of an encode with none of its caller's ([[Codec.encode]]): `limits.max-proof-weight`, 2^24, the
   * bound every verifier puts on its input, the same in every SDK (canonical-encoding.md section 2). A model can share
   * its parts (a caller's `CanonicalValue` held many times), so a model of a few hundred bytes can stand for a value
   * far heavier, which encoding would build node by node: the budget refuses it first. Encode a heavier model within a
   * budget of its own ([[Codec.encodeWithin]]).
   */
  val DefaultEncodingWeight: Long = xyz.kd5ujc.models.limits.MaxProofWeight.toLong

  /** A step of an encode, on its own stack ([[cats.Eval]]), ended by the first refusal. */
  type Step[A] = EitherT[Eval, Refusal, A]

  /**
   * An encoding, run on a stack of its own ([[cats.Eval]]), given what its encode has built so far ([[Tally]]) and
   * passing on what it has built with it: a container's children are encoded as it runs, each when it is reached, never
   * as the container's encoding is built, so a model holding itself takes no host stack per level. Opaque: outside
   * this object an encoding is only built by the codecs' own steps and passed on, so every node it builds is charged,
   * and no caller reads or replaces the tally.
   */
  opaque type Encoded = StateT[Step, Tally, CanonicalValue]

  /** One entry of a record's map, as [[Encoded]] and as opaque: absent (`None`) for an absent optional field. */
  opaque type Entry = StateT[Step, Tally, Option[(String, CanonicalValue)]]

  /**
   * What one encode has built (Rust's `Tally`), against its budget as applied, which the run owns: the weight its value
   * keeps, charged as each node is built against the budget, and the weight of the null members (and their keys) its
   * maps and records drop, charged apart against an allowance of the budget or [[DefaultEncodingWeight]], whichever is
   * larger. Built only here, empty at the root, so a codec that hands its children another level ([[leveled]]) charges
   * them against the run's budget all the same; no caller builds one, or reaches one ([[Encoded]] is opaque).
   */
  final class Tally private[Codec] (val kept: Long, val dropped: Long, val budget: Long) {

    /** This tally with `kept` and `dropped`, its budget unchanged. */
    private[Codec] def copy(kept: Long = kept, dropped: Long = dropped): Tally = new Tally(kept, dropped, budget)
  }

  /**
   * Where a value is encoded: its nesting level (0 at the root, one more inside each container that fits, [[nested]])
   * and, at the root, the weight budget its run applies ([[run]]): the run's tally holds it, so no level a codec hands
   * down changes it. Opaque, so no caller can start an encoding below the root or nest past the limit unchecked.
   */
  opaque type Level = At

  final private case class At(depth: Int, budget: Long)

  object Level {

    /**
     * The root of an encode within `maxWeight`, as applied: below 0 it is 0, past [[Cbor.MaxEncodedBytes]] that
     * ceiling, as no value is heavier than its encoding is long, so none heavier encodes.
     */
    def root(maxWeight: Long): Level = At(0, applied(maxWeight))

    /** A budget as applied: below 0 it is 0, past [[Cbor.MaxEncodedBytes]] that ceiling. */
    private[Codec] def applied(maxWeight: Long): Long = math.max(0L, math.min(maxWeight, Cbor.MaxEncodedBytes.toLong))

    /** The root of an encode within [[DefaultEncodingWeight]]. */
    val Root: Level = root(DefaultEncodingWeight)

    extension (level: Level) {

      /** The weight budget a run from this level applies: at most [[Cbor.MaxEncodedBytes]]. */
      def budget: Long = level.budget
    }
  }

  /**
   * `encoding` run from `root`, its tally empty and its budget `root`'s as applied (a level Java builds whole is
   * applied as [[Level.root]] applies one), a null value charged there (a leaf leaves a null to its container, and the
   * root has none): the value, or the first refusal. The value is checked once more by its weight against the budget
   * the run applied, held here and not in the tally: what the charges already hold for every encoding.
   */
  def run(root: Level)(encoding: Level => Encoded): Either[Refusal, CanonicalValue] = {
    val budget = Level.applied(root.budget)
    encoding(root)
      .flatMap(v => kept(v).as(v))
      .runA(new Tally(0L, 0L, budget))
      .value
      .value
      .flatMap(v => Either.cond(v.weight <= budget, v, Cbor.TooLarge(budget.toInt)))
  }

  /** [[run]] from the root of an encode within `maxWeight` ([[Level.root]]). */
  private def rooted(maxWeight: Long)(encoding: Level => Encoded): Either[Refusal, CanonicalValue] =
    run(Level.root(maxWeight))(encoding)

  /**
   * The level inside a container at `level`, if a container fits there: `DepthExceeded` at
   * [[CanonicalValue.MaxDepth]], before the container encodes any child (Rust's `nested`, Go's `Nested`).
   */
  def nested(level: Level): Either[CanonicalError, Level] =
    Either.cond(
      level.depth < CanonicalValue.MaxDepth,
      level.copy(depth = level.depth + 1),
      CanonicalError.DepthExceeded(CanonicalValue.MaxDepth)
    )

  /** [[nested]], then `inside` at the level inside: what a container encodes once it fits. */
  private def inside[B](level: Level)(encode: Level => StateT[Step, Tally, B]): StateT[Step, Tally, B] =
    lifted(nested(level)).flatMap(encode)

  /** A step that is `e`: its value, or its refusal. */
  private def lifted[B](e: Either[Refusal, B]): StateT[Step, Tally, B] = StateT.liftF(EitherT.fromEither[Eval](e))

  /** A step refused as `r`. */
  private[canonical] def refused[B](r: Refusal): StateT[Step, Tally, B] = lifted(r.asLeft)

  /** A codec's misuse, refused as its encoding ([[Codec.encodeAt]]). */
  private def misuseRefused(m: CodecMisuse): Encoded = refused(mismatch(SchemaReason.Misuse(m)))

  /** An encoding as the step it is, for this object's own combinators. */
  private def step(e: Encoded): StateT[Step, Tally, CanonicalValue] = e

  /** `encoding` of `a` at `level` as a step of the encoding's own stack ([[Codec.deferred]]). */
  private def stepped[A](encoding: (A, Level) => Encoded, a: A, level: Level): Encoded =
    StateT(tally => EitherT(Eval.defer(encoding(a, level).run(tally).value)))

  private val done: StateT[Step, Tally, Unit] = StateT.pure(())

  /** The refusal past `t`'s budget, its limit the budget as applied. */
  private def tooLarge(t: Tally): Refusal = Cbor.TooLarge(t.budget.toInt)

  /** Whether `n` more of weight fit the budget after `t`, charging nothing. */
  private def room(t: Tally, n: Long): Boolean = n <= t.budget && t.kept <= t.budget - n

  /** `w` more of the value's weight counted, or the refusal past the budget. */
  private def charge(w: Long): StateT[Step, Tally, Unit] =
    StateT(t => EitherT.fromEither[Eval](Either.cond(room(t, w), (t.copy(kept = t.kept + w), ()), tooLarge(t))))

  /**
   * `w` more of the weight the maps and records drop (their null members and keys) counted, or the refusal past the
   * allowance, [[DefaultEncodingWeight]] or the budget if larger, as `TooLarge` with the allowance as its limit.
   */
  private def drop(w: Long): StateT[Step, Tally, Unit] =
    StateT { t =>
      val allowance = math.max(t.budget, DefaultEncodingWeight)
      EitherT.fromEither[Eval](
        Either.cond(
          w <= allowance && t.dropped <= allowance - w,
          (t.copy(dropped = t.dropped + w), ()),
          Cbor.TooLarge(allowance.toInt): Refusal
        )
      )
    }

  /**
   * A map of `n` entries opened, its own node charged, or the refusal past the budget: each entry weighs at least 2, a
   * kept one against the budget (its value and its key) and a dropped one against the allowance (its key and its null),
   * so a map of more than ⌊b/2⌋ + ⌊a/2⌋ entries, for the budget b and the allowance a left, is refused as the budget's
   * `TooLarge`, in O(1), before any key is read (`canonical-encoding.md` section 2). No map within that count is.
   */
  private def entries(n: Int): StateT[Step, Tally, Unit] =
    StateT { t =>
      val most = (t.budget - t.kept) / 2L + (math.max(t.budget, DefaultEncodingWeight) - t.dropped) / 2L
      EitherT.fromEither[Eval](Either.cond(n.toLong <= most, (t, ()), tooLarge(t)))
    }

  /** A text's or byte string's weight: one node and its length in bytes. */
  private def sized(n: Long): Long = Weight.add(1L, n)

  /**
   * A text's weight (one node and its length as charged, [[Utf16.chargedLength]]), measured only when its UTF-16
   * length, which is no more than that length, fits `left`: past it, the weight of that length, which is refused as the
   * measured one would be, so a text past the budget is never scanned here. A map key has been scanned once already, as
   * its map took the encoded keys' order ([[EncodedOrder]]), before the first value.
   */
  private def textWeight(s: String, left: Long): Long = {
    val lower = sized(s.length.toLong)
    if (lower > left) lower else sized(Utf16.chargedLength(s))
  }

  /** A text charged by its length, before its content is read ([[textWeight]]). */
  private def chargeText(s: String): StateT[Step, Tally, Unit] =
    StateT.inspect[Step, Tally, Long](t => textWeight(s, t.budget - t.kept)).flatMap(charge)

  /** A map's key dropped with its null value: its weight and the null's, charged to the allowance ([[drop]]). */
  private def dropKey(k: String): StateT[Step, Tally, Unit] =
    StateT
      .inspect[Step, Tally, Long](t => textWeight(k, math.max(t.budget, DefaultEncodingWeight) - t.dropped - 1L))
      .flatMap(w => drop(Weight.add(w, 1L)))

  /** A null `v` kept by its container, charged there (a leaf leaves a null to its container). */
  private def kept(v: CanonicalValue): StateT[Step, Tally, Unit] =
    v match {
      case CNull => charge(1L)
      case _     => done
    }

  /** A leaf's value, charged by its weight; a null is charged by its container, which keeps it or drops it. */
  private def leaf(v: CanonicalValue): Encoded =
    v match {
      case CNull => StateT.pure(v)
      case _     => charge(v.weight).as(v)
    }

  /** Each of `xs` encoded by `f`, in order, each when the one before it is built: no work past the first refusal. */
  private def each[X, B](xs: Vector[X])(f: X => StateT[Step, Tally, B]): StateT[Step, Tally, Vector[B]] =
    eachOf(LazyList.from(xs))(f)

  /**
   * Each of `xs` encoded by `f`, in order, each taken when the one before it is built, so none past the first refusal
   * is taken: a step at a time, on the encoding's own stack.
   */
  private def eachOf[X, B](xs: LazyList[X])(f: X => StateT[Step, Tally, B]): StateT[Step, Tally, Vector[B]] = {
    def from(rest: LazyList[X], built: Vector[B]): StateT[Step, Tally, Vector[B]] =
      rest.headOption.fold(StateT.pure[Step, Tally, Vector[B]](built))(x => f(x).flatMap(b => from(rest.drop(1), built :+ b)))
    StateT(t => EitherT(Eval.defer(from(xs, Vector.empty).run(t).value)))
  }

  private[canonical] def mismatch(reason: SchemaReason): CanonicalError = CanonicalError.TypeMismatch(reason)

  /**
   * A codec misused as `how`, from how it was built: it refuses every value, both ways, before reading it. A codec built
   * from a misused part ([[vector]], [[textMap]], [[sizedMatching]], [[Codec.imap]], [[CanonicalDecoder.family]], a
   * [[defer]]red reference, a decoder's [[choice]] of a misused alternative, found when the codec is first used) is
   * misused as it is, so no empty array or map hides it; a record's field ([[optionalField]],
   * [[CanonicalDecoder.Fields]]) is no part of the record's codec: its misuse is refused as the field is encoded or
   * decoded, before the field is looked up (a generated record's companion builds each field's codec once, on first use,
   * so its misuse is found once).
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

  /** Text of any length, charged by its length before its UTF-16 is checked. */
  val text: Codec[String] = leveled((s, _) => chargeText(s) >> lifted(CanonicalValue.text(s)), CanonicalDecoder.text)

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

  /**
   * Text whose UTF-8 encoding is `lo` to `hi` bytes long (RFC 8610 `.size` on a text string counts bytes): charged by
   * its length, then its UTF-16 checked, then its size.
   */
  def sizedText(lo: Int, hi: Option[Int]): Codec[String] =
    if (!CanonicalDecoder.sizeBounds(lo.toLong, hi.map(_.toLong))) boundsMisuse
    else leveled((s, _) => chargeText(s) >> lifted(sizedChecked(s, lo, hi)), CanonicalDecoder.sizedText(lo, hi))

  /** `s` as a text, its UTF-16 checked, then its UTF-8 length against `lo` and `hi`. */
  private def sizedChecked(s: String, lo: Int, hi: Option[Int]): Either[CanonicalError, CanonicalValue] =
    CanonicalValue.text(s).flatMap { t =>
      val n = Utf16.utf8Length(s)
      Either.cond(n >= lo && hi.forall(n <= _), t, mismatch(SchemaReason.TextLength(n, lo, hi)))
    }

  /** `s`, if it matches `pattern`, as a text. */
  private def matched(s: String, pattern: TextPattern): Either[CanonicalError, CanonicalValue] =
    Either.cond(pattern.matches(s), s, mismatch(SchemaReason.PatternMismatch(pattern, Preview.of(s)))).flatMap(CanonicalValue.text)

  /** Exactly the integer `a`; `A` is its singleton type, so the value is fixed by the type. */
  def literalInt[A <: Int & Singleton](a: A): Codec[A] =
    Codec(
      _ => CInt(a).asRight,
      CanonicalDecoder.int.emap(i => Either.cond(i == BigInt(a), a, DecodeReason.IntegerLiteral(a, i.signum < 0, MagnitudeBits.of(i))))
    )

  /** Exactly the text `a`, as its singleton type, charged by its length before it is built. */
  def literalText[A <: String & Singleton](a: A): Codec[A] =
    leveled(
      (_, _) => chargeText(a) >> lifted(CanonicalValue.text(a)),
      CanonicalDecoder.text.emap(t => Either.cond(t == a, a, DecodeReason.TextLiteral(Preview.of(a), Preview.of(t))))
    )

  /** Text matching the whole of `pattern` (CDDL `.regexp`), one of the profile's patterns: charged by its length first. */
  def matching(pattern: TextPattern): Codec[String] =
    leveled(
      (s, _) => chargeText(s) >> lifted(matched(s, pattern)),
      CanonicalDecoder.text.emap(t => Either.cond(pattern.matches(t), t, DecodeReason.PatternMismatch(pattern, Preview.of(t))))
    )

  /**
   * Text of `lo` to `hi` UTF-8 bytes matching `pattern` (`(text .size (lo..hi)) .regexp "pattern"`): charged once, as
   * the one text it is, by its length; then the size, so a text past it is refused by its length before the pattern
   * reads it.
   */
  def sizedMatching(pattern: TextPattern, lo: Int, hi: Option[Int]): Codec[String] = {
    val sized = sizedText(lo, hi)
    val patterned = matching(pattern)
    sized.misuse.fold(
      leveled[String](
        (s, _) => chargeText(s) >> lifted(sizedChecked(s, lo, hi).flatMap(_ => matched(s, pattern))),
        (v: CanonicalValue) => sized.decoder.decode(v).flatMap(_ => patterned.decoder.decode(v))
      )
    )(misused)
  }

  /** A preview's length, built once, so [[preview]] never builds it (or walks its misuse) again for each preview. */
  private val previewLength: Codec[Long] = longIn(0L, Preview.MaxDecodedLength)

  /**
   * A preview by its normative fields, `{"head": text, "length": uint}` (conformance.md section 8): decoded only as
   * [[Preview.of]] could have built it ([[Preview.decoded]]), its length at most [[Preview.MaxDecodedLength]].
   */
  val preview: Codec[Preview] =
    leveled(
      (p, level) => record(level)(inner => List(field("head", text, p.head, inner), field("length", previewLength, p.length, inner))),
      CanonicalDecoder.record(Set("head", "length")) { f =>
        for {
          head   <- f.required("head")(using CanonicalDecoder.text)
          length <- f.required("length")(using previewLength.decoder)
          p      <- CanonicalDecoder.lifted(Preview.decoded(head, length).leftMap(r => DecodeFailure(Nil, DecodeReason.InvalidPreview(r))))
        } yield p
      }
    )

  /**
   * A map with arbitrary text keys and values of one type (CDDL `{ * text => T }`). Its keys are the caller's, so it is
   * ordered, never hashed. Its values are encoded, and decoded, in the canonical order of the encoded keys (the shorter
   * UTF-8 first, then code-point order: `canonical-encoding.md` section 2), the order the encoding writes them in and
   * every SDK takes them in, whatever the map's own order: each is taken from [[EncodedOrder]] as the one before it is
   * built, so the first refusal is the first in that order and none past it is taken. A map of more entries than the
   * budget and allowance left could hold, at 2 an entry, is refused by its count first, before any key is read.
   */
  def textMap[A](value: Codec[A]): Codec[CanonicalEntries[A]] =
    leveled(
      // its own node as it opens, then its count, before any key is read or ordered, then each value, then its key:
      // kept with it (charged by its length), or dropped with a null, charged apart
      (m, level) =>
        inside(level)(inner =>
          (charge(1L) >> entries(m.size)).flatMap(_ =>
            eachOf(EncodedOrder.of(m.iterator)) {
              case (k, v) =>
                step(value.deferred(v, inner)).flatTap {
                  case CNull => dropKey(k)
                  case _     => chargeText(k)
                }
                  .map(k -> _)
            }
          )
        ).flatMap(es => lifted(CanonicalValue.map(es))),
      CanonicalDecoder.carrying(List(value.decoder)) {
        case CMap(entries) =>
          CanonicalDecoder.entries(entries)((k, v) => value.decoder.decodeUnchecked(v).leftMap(_.atKey(k)))
        case other => CanonicalDecoder.failed(DecodeFailure(Nil, DecodeReason.ExpectedType(Vector(ValueKind.Map), ValueKind.of(other))))
      }
    )

  /**
   * A homogeneous array of `min` to `max` elements: bounds other than [[CanonicalDecoder.sizeBounds]]'s, or a misused
   * element, are its misuse. Its level is checked before its length, as Rust and Go check them; then its own node is
   * charged, and its length against the budget left (each element weighs at least 1), as `TooLarge` with the budget,
   * then against the encoding ceiling's reach (its head and a byte for each element), as `TooLarge` with the ceiling,
   * before any element is encoded; then each element as it is built, a null kept by the array and charged here.
   */
  def vector[A](element: Codec[A], min: Int, max: Option[Int]): Codec[Vector[A]] =
    if (!CanonicalDecoder.sizeBounds(min.toLong, max.map(_.toLong))) boundsMisuse
    else
      leveled(
        (xs, level) =>
          inside(level) { inner =>
            if (xs.size < min || max.exists(xs.size > _)) refused(mismatch(SchemaReason.ArrayLength(xs.size.toLong, min, max)))
            else
              charge(1L) >> reach(xs.size.toLong) >>
              each(xs)(x => step(element.deferred(x, inner)).flatTap(kept)).flatMap(vs => lifted(CanonicalValue.array(vs)))
          },
        CanonicalDecoder.vector(min, max)(using element.decoder)
      )

  /**
   * Whether an array of `n` elements fits what is left of the budget (each element weighs at least 1), else `TooLarge`
   * with the budget; then whether its encoding can fit the ceiling ([[Cbor.arrayFits]]), else `TooLarge` with it.
   */
  private def reach(n: Long): StateT[Step, Tally, Unit] =
    StateT.inspectF[Step, Tally, Unit](t =>
      EitherT.fromEither[Eval](
        if (!room(t, n)) tooLarge(t).asLeft
        else if (!Cbor.arrayFits(n)) (Cbor.TooLarge(Cbor.MaxEncodedBytes): Refusal).asLeft
        else ().asRight
      )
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
      case None    => value.fold[Entry](StateT.pure(None))(field(key, codec, _, level))
      case Some(m) => refused(mismatch(SchemaReason.Misuse(m)))
    }

  /**
   * The map of a record at `level`: [[nested]] first, so a record past the depth limit is refused before `fields`
   * encodes any entry, each at the level inside it; then its own node and the keys it keeps are charged, and the null
   * fields it drops with their keys, apart, each key as a text is charged ([[Utf16.chargedLength]]).
   */
  def record(level: Level)(fields: Level => List[Entry]): Encoded =
    inside(level) { inner =>
      each(fields(inner).toVector)(identity).flatMap { fs =>
        val entries = fs.flatten
        val (own, dropped) = entries.foldLeft((1L, 0L)) {
          case ((own, dropped), (k, CNull)) => (own, Weight.add(dropped, Weight.add(sized(Utf16.chargedLength(k)), 1L)))
          case ((own, dropped), (k, _))     => (Weight.add(own, sized(Utf16.chargedLength(k))), dropped)
        }
        charge(own) >> (if (dropped > 0L) drop(dropped) else done) >> lifted(CanonicalValue.map(entries))
      }
    }

  /**
   * The decoder of a choice of records and texts: the alternative of a record choice whose key set fits a value, every
   * required key present and no key outside the alternative, or the text alternative a text names. The generator only
   * accepts choices where at most one alternative can fit. A value of a kind the choice has no alternative of is
   * `ExpectedType` with the kinds it has (a map when it has records, a text when it has texts), the same in every SDK.
   * A choice of nothing (`SchemaNames`), or of a misused alternative, is the codec's own fault: its misuse, refused before
   * any value is read, by it and by a decoder built from it ([[CanonicalDecoder.misuse]]), as an empty array of it
   * refuses it. The alternatives are listed on first use, once construction is over (a choice of records that hold it),
   * and the one chosen is read as a step of the decoding's own stack ([[CanonicalDecoder.Decoded]]).
   */
  def choice[A](
    alternatives: => List[(Iterable[String], Iterable[String], CanonicalDecoder[A])],
    texts:        => List[(String, A)] = Nil
  ): CanonicalDecoder[A] = {
    lazy val records = alternatives
    lazy val named = texts
    CanonicalDecoder.carrying(records.map(_._3), Option.when(records.isEmpty && named.isEmpty)(CodecMisuse.SchemaNames))(
      chosen(_, records, named)
    )
  }

  /** The alternative of `value` among `alternatives` and `texts` ([[choice]]), decoded. */
  def selectAlternative[A](
    value:        CanonicalValue,
    alternatives: List[(Iterable[String], Iterable[String], CanonicalDecoder[A])],
    texts:        List[(String, A)] = Nil
  ): Either[DecodeFailure, A] = choice(alternatives, texts).decode(value)

  /** [[choice]]'s step, its misuse refused: the alternative `value` names, read unchecked. */
  private def chosen[A](
    value:        CanonicalValue,
    alternatives: List[(Iterable[String], Iterable[String], CanonicalDecoder[A])],
    texts:        List[(String, A)]
  ): CanonicalDecoder.Decoded[A] = {
    val expected = Vector(ValueKind.Map).filter(_ => alternatives.nonEmpty) ++ Vector(ValueKind.Text).filter(_ => texts.nonEmpty)
    def wrongKind(other: CanonicalValue): CanonicalDecoder.Decoded[A] =
      CanonicalDecoder.failed(DecodeFailure(Nil, DecodeReason.ExpectedType(expected, ValueKind.of(other))))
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
          .fold(CanonicalDecoder.failed[A](DecodeFailure(Nil, DecodeReason.NoMapAlternative(keys.size))))(_.decodeUnchecked(value))
    }
  }
}
