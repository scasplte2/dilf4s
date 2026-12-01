package xyz.kd5ujc.core.canonical

/** A JSON value's kind: how a JSON decoder's refusal names the value it was given, never by the value (conformance.md §8). */
enum JsonKind(val label: String) {
  case Null extends JsonKind("null")
  case Boolean extends JsonKind("boolean")
  case Number extends JsonKind("number")
  case String extends JsonKind("string")
  case Array extends JsonKind("array")
  case Object extends JsonKind("object")
}

/**
 * Why a JSON decoder (circe's, through `CanonicalCirce`) refused a value: a closed projection of the decoder's own reason
 * that holds its texts only as previews and the refused value only as its kind, so it is bounded by constants however
 * large the value was (conformance.md §8).
 */
enum JsonDecoderReason {

  /** The decoder expected `expected` (its own name for a type, previewed) and was given a value of kind `actual`. */
  case WrongType(expected: Preview, actual: JsonKind)

  /** A required object member was absent: the path names it. */
  case MissingField

  /** The decoder's own reason, previewed. */
  case Custom(reason: Preview)

  def message: String = this match {
    case WrongType(expected, actual) => s"expected ${expected.short}, got ${actual.label}"
    case MissingField                => "missing field"
    case Custom(reason)              => reason.toString
  }
}

/** One step of a [[JsonDecoderPath]] from the root: an object member, its name previewed, or an array index. */
enum JsonPathSegment {
  case Key(name: Preview)
  case Index(index: Long)

  def short: String = this match {
    case Key(name)    => s".${name.short}"
    case Index(index) => s"[$index]"
  }
}

/**
 * Where a JSON decoder refused, from the root: the first [[JsonDecoderPath.MaxSegments]] segments, each a previewed
 * member name or an index, and the whole path's `depth`. [[JsonDecoderPath.of]] is the only way to build one, so a path
 * holds at most that many segments however deep the decoder went.
 */
sealed abstract case class JsonDecoderPath private (segments: Vector[JsonPathSegment], depth: Int) {

  /** Whether the path was deeper than [[segments]]. */
  def truncated: Boolean = segments.size < depth

  /** The segments as `.name` and `[i]`, `<root>` for none, then `…` and the depth when truncated. */
  def short: String =
    if (depth == 0) "<root>"
    else segments.map(_.short).mkString + (if (truncated) s"… (depth $depth)" else "")
}

object JsonDecoderPath {

  /** The most segments a path keeps. */
  val MaxSegments: Int = 16

  /**
   * The path of `segments`, from the root. The segments kept are taken through a `LazyList` of their iterator, never
   * the collection's own `take`, so a view is mapped, and any `Iterable` read, only as far as the segments kept.
   */
  def of(segments: Iterable[JsonPathSegment]): JsonDecoderPath =
    new JsonDecoderPath(LazyList.from(segments.iterator).take(MaxSegments).toVector, segments.size) {}
}
