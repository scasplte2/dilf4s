package xyz.kd5ujc.dilf4s.error;

/**
 * Why the reference refused a value outside its schema ({@link CanonicalError.Mismatch.Schema}): sizes and bounds, a
 * previewed pattern, or a JSON decoder's refusal projected to bounded typed details ({@code docs/specs/conformance.md}
 * section 8). It holds caller text only as a {@link Preview}.
 */
public sealed interface SchemaReason
  permits
    SchemaReason.ScaleBound,
    SchemaReason.JsonDecoderRefusal,
    SchemaReason.IntegerRange,
    SchemaReason.ByteSize,
    SchemaReason.TextSize,
    SchemaReason.ArraySize,
    SchemaReason.PatternMismatch {

  /**
   * A scale bound outside {@code 0..maximum}.
   *
   * @param actual the bound given
   * @param maximum the largest bound accepted
   */
  record ScaleBound(int actual, int maximum) implements SchemaReason {}

  /**
   * A JSON decoder refused the value.
   *
   * @param reason why, by its typed details
   * @param path where, from the root, if the decoder named a path
   */
  record JsonDecoderRefusal(JsonDecoderReason reason, java.util.Optional<JsonDecoderPath> path) implements SchemaReason {}

  /**
   * An integer outside its schema's range.
   *
   * @param actualBits the integer's bit length
   * @param minimum the range's lower end, if it has one
   * @param maximum the range's upper end, if it has one
   */
  record IntegerRange(int actualBits, java.util.Optional<IntegerBound> minimum, java.util.Optional<IntegerBound> maximum)
    implements SchemaReason {}

  /**
   * A byte string outside its schema's size.
   *
   * @param actual its length in bytes
   * @param minimum the least length accepted
   * @param maximum the greatest length accepted, if there is one
   */
  record ByteSize(long actual, long minimum, java.util.OptionalLong maximum) implements SchemaReason {}

  /**
   * Text outside its schema's size.
   *
   * @param actual its length in UTF-8 bytes
   * @param minimum the least length accepted
   * @param maximum the greatest length accepted, if there is one
   */
  record TextSize(long actual, long minimum, java.util.OptionalLong maximum) implements SchemaReason {}

  /**
   * An array outside its schema's size.
   *
   * @param actual its number of elements
   * @param minimum the fewest accepted
   * @param maximum the most accepted, if there is a most
   */
  record ArraySize(int actual, int minimum, java.util.OptionalInt maximum) implements SchemaReason {}

  /**
   * Text that does not match its schema's pattern.
   *
   * @param pattern the pattern, previewed
   */
  record PatternMismatch(Preview pattern) implements SchemaReason {}

  /** Why a JSON decoder refused a value: its texts only as previews, and the value only by its kind. */
  sealed interface JsonDecoderReason permits JsonDecoderReason.WrongType, JsonDecoderReason.MissingField, JsonDecoderReason.Custom {

    /**
     * The decoder expected another type than the value's kind.
     *
     * @param expected the decoder's own name for the type it expected, previewed
     * @param actual the kind of the value it was given
     */
    record WrongType(Preview expected, JsonKind actual) implements JsonDecoderReason {}

    /** A required object member was absent: the path names it. */
    record MissingField() implements JsonDecoderReason {}

    /**
     * The decoder's own reason.
     *
     * @param reason the reason, previewed
     */
    record Custom(Preview reason) implements JsonDecoderReason {}
  }

  /** A JSON value's kind: how a decoder's refusal names the value it was given, never by the value. */
  enum JsonKind {
    /** {@code null}. */
    NULL,
    /** A boolean. */
    BOOLEAN,
    /** A number. */
    NUMBER,
    /** A string. */
    STRING,
    /** An array. */
    ARRAY,
    /** An object. */
    OBJECT
  }

  /**
   * Where a JSON decoder refused, from the root: its first segments, and the whole path's depth.
   *
   * @param segments the first segments, at most 16
   * @param depth the whole path's number of segments
   */
  record JsonDecoderPath(java.util.List<JsonPathSegment> segments, int depth) {
    /** The segments as given, copied unmodifiable (null kept as null: a record's constructor never throws). */
    public JsonDecoderPath {
      segments = segments == null ? null : java.util.Collections.unmodifiableList(new java.util.ArrayList<>(segments));
    }
  }

  /** One step of a {@link JsonDecoderPath}: an object member, its name previewed, or an array index. */
  sealed interface JsonPathSegment permits JsonPathSegment.Key, JsonPathSegment.Index {

    /**
     * An object member.
     *
     * @param name its name, previewed
     */
    record Key(Preview name) implements JsonPathSegment {}

    /**
     * An array element.
     *
     * @param index its index
     */
    record Index(long index) implements JsonPathSegment {}
  }

  /** An end of a schema's integer range: exactly within 128 bits, and a wider end by its sign and bit length. */
  sealed interface IntegerBound permits IntegerBound.Exact, IntegerBound.Wide {

    /**
     * An end held exactly.
     *
     * @param value the end
     */
    record Exact(java.math.BigInteger value) implements IntegerBound {}

    /**
     * An end wider than 128 bits.
     *
     * @param negative whether it is negative
     * @param bits its bit length
     */
    record Wide(boolean negative, int bits) implements IntegerBound {}
  }
}
