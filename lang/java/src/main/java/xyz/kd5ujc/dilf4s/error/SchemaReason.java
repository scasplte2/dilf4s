package xyz.kd5ujc.dilf4s.error;

/**
 * Why a value or an argument does not fit its type ({@link CanonicalError.TypeMismatch}): {@code schema-reason} of
 * {@code shared/schemas/codec-errors.cddl}, its cases named and shaped as the schema's. The reference's refusals of a
 * value outside its schema are the schema's cases (sizes and bounds, a pattern, a JSON decoder's refusal projected to
 * bounded typed details: {@code docs/specs/conformance.md} section 8); a null argument is {@link NullArgument}, Java's
 * host case, by the parameter's role. It holds caller text only as a {@link Preview}.
 */
public sealed interface SchemaReason
  permits
    SchemaReason.ScaleBound,
    SchemaReason.JsonDecoderRefusal,
    SchemaReason.IntegerRange,
    SchemaReason.ByteLength,
    SchemaReason.TextLength,
    SchemaReason.ArrayLength,
    SchemaReason.PatternMismatch,
    SchemaReason.NullArgument {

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
   * @param path where, from the root
   */
  record JsonDecoderRefusal(JsonDecoderReason reason, JsonDecoderPath path) implements SchemaReason {}

  /**
   * An integer outside its schema's range.
   *
   * @param bits the integer's bit length, never its digits
   * @param lower the range's lower end, if it has one
   * @param upper the range's upper end, if it has one
   */
  record IntegerRange(long bits, java.util.Optional<IntegerBound> lower, java.util.Optional<IntegerBound> upper)
    implements SchemaReason {}

  /**
   * A byte string outside its schema's size.
   *
   * @param actual its length in bytes
   * @param lower the least length accepted
   * @param upper the greatest length accepted, if there is one
   */
  record ByteLength(long actual, long lower, java.util.OptionalLong upper) implements SchemaReason {}

  /**
   * Text outside its schema's size.
   *
   * @param actual its length in UTF-8 bytes
   * @param lower the least length accepted
   * @param upper the greatest length accepted, if there is one
   */
  record TextLength(long actual, long lower, java.util.OptionalLong upper) implements SchemaReason {}

  /**
   * An array outside its schema's size.
   *
   * @param actual its number of elements
   * @param lower the fewest accepted
   * @param upper the most accepted, if there is a most
   */
  record ArrayLength(long actual, long lower, java.util.OptionalLong upper) implements SchemaReason {}

  /**
   * Text that does not match its schema's pattern.
   *
   * @param pattern the pattern
   * @param actual the text, previewed
   */
  record PatternMismatch(ProfilePattern pattern, Preview actual) implements SchemaReason {}

  /**
   * A null argument: Java's host case, where the schema's dynamically typed SDKs name an argument of the wrong host
   * type by its position.
   *
   * @param argument the argument that was null, by its role
   */
  record NullArgument(Argument argument) implements SchemaReason {}

  /** A {@code .regexp} pattern of the profile ({@code profile-pattern}). */
  enum ProfilePattern {
    /** {@code ([0-9a-f]{2})*}: lowercase hex of whole bytes. */
    HEX("([0-9a-f]{2})*"),
    /** {@code 0x([0-9a-f]{2})*}: the same, {@code 0x}-prefixed. */
    HEX0X("0x([0-9a-f]{2})*"),
    /** {@code 0|[1-9][0-9]*}: a decimal without leading zeros. */
    DECIMAL("0|[1-9][0-9]*"),
    /** The versioned trie's state-key grammar. */
    STATE_KEY("[a-z0-9][a-z0-9._-]*(/[a-z0-9][a-z0-9._-]*)*");

    private final String wire;

    ProfilePattern(String wire) {
      this.wire = wire;
    }

    /**
     * The pattern as the schema writes it: for presentation and the wire, never to branch on.
     *
     * @return the pattern's text
     */
    public String wire() {
      return wire;
    }
  }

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

  /** Where a JSON decoder refused, from the root ({@code json-decoder-path}). */
  sealed interface JsonDecoderPath permits JsonDecoderPath.Unnamed, JsonDecoderPath.Path {

    /** The decoder's history names no path from the root. */
    record Unnamed() implements JsonDecoderPath {}

    /**
     * A path from the root: its first segments, and the whole path's depth.
     *
     * @param segments the first segments, at most 16
     * @param depth the whole path's number of segments
     */
    record Path(java.util.List<PathSegment> segments, long depth) implements JsonDecoderPath {
      /** The segments as given, copied unmodifiable (null kept as null: a record's constructor never throws). */
      public Path {
        segments = segments == null ? null : java.util.Collections.unmodifiableList(new java.util.ArrayList<>(segments));
      }
    }
  }

  /** One step of a path from the root ({@code path-segment}): a map key or object member, previewed, or an index. */
  sealed interface PathSegment permits PathSegment.Key, PathSegment.Index {

    /**
     * A map key or object member.
     *
     * @param key the key, previewed
     */
    record Key(Preview key) implements PathSegment {}

    /**
     * An array element.
     *
     * @param index its index, from 0
     */
    record Index(long index) implements PathSegment {}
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
    record Wide(boolean negative, long bits) implements IntegerBound {}
  }
}
