package xyz.kd5ujc.dilf4s.error;

/**
 * Why a canonical value, encoding or JSON text was refused ({@code shared/schemas/codec-errors.cddl}). Its {@link
 * TypeMismatch} is a typed value outside its schema, a zero denominator, or a null argument, by {@link Mismatch}.
 */
public sealed interface CanonicalError
  permits
    CanonicalError.UnpairedSurrogate,
    CanonicalError.DuplicateKey,
    CanonicalError.RationalTooWide,
    CanonicalError.IntegerTooWide,
    CanonicalError.JsonSyntax,
    CanonicalError.InvalidNumber,
    CanonicalError.NotJsonRepresentable,
    CanonicalError.TypeMismatch,
    CanonicalError.UnexpectedEnd,
    CanonicalError.TrailingBytes,
    CanonicalError.DepthExceeded,
    CanonicalError.NonCanonical,
    CanonicalError.Unsupported,
    CanonicalError.InvalidUtf8 {

  /**
   * The kind.
   *
   * @return the kind, whose {@link Kind#wire()} is the name the schema and the vectors give it
   */
  Kind kind();

  /** {@code UnpairedSurrogate}. */
  record UnpairedSurrogate() implements CanonicalError {
    @Override
    public Kind kind() {
      return Kind.UNPAIRED_SURROGATE;
    }
  }

  /** {@code DuplicateKey}. */
  record DuplicateKey(Preview key) implements CanonicalError {
    @Override
    public Kind kind() {
      return Kind.DUPLICATE_KEY;
    }
  }

  /** {@code RationalTooWide}. */
  record RationalTooWide(long limit) implements CanonicalError {
    @Override
    public Kind kind() {
      return Kind.RATIONAL_TOO_WIDE;
    }
  }

  /** {@code IntegerTooWide}. */
  record IntegerTooWide(long limit) implements CanonicalError {
    @Override
    public Kind kind() {
      return Kind.INTEGER_TOO_WIDE;
    }
  }

  /** {@code JsonSyntax}. */
  record JsonSyntax(long offset, JsonSyntaxReason reason) implements CanonicalError {
    @Override
    public Kind kind() {
      return Kind.JSON_SYNTAX;
    }
  }

  /** {@code InvalidNumber}. */
  record InvalidNumber(java.util.OptionalLong length, java.util.OptionalLong offset, java.util.Optional<NumberBound> bound) implements CanonicalError {
    @Override
    public Kind kind() {
      return Kind.INVALID_NUMBER;
    }
  }

  /** {@code NotJsonRepresentable}. */
  record NotJsonRepresentable(NotJson what) implements CanonicalError {
    @Override
    public Kind kind() {
      return Kind.NOT_JSON_REPRESENTABLE;
    }
  }

  /**
   * {@code TypeMismatch}: what does not fit its type.
   *
   * @param mismatch what does not fit, never the value itself
   */
  record TypeMismatch(Mismatch mismatch) implements CanonicalError {
    @Override
    public Kind kind() {
      return Kind.TYPE_MISMATCH;
    }
  }

  /** What a {@link TypeMismatch} refused. */
  sealed interface Mismatch permits Mismatch.NullArgument, Mismatch.ZeroDenominator, Mismatch.Schema {

    /**
     * A null argument.
     *
     * @param argument the argument that was null
     */
    record NullArgument(Argument argument) implements Mismatch {}

    /** A zero denominator ({@code Value.number}): no canonical value is that number. */
    record ZeroDenominator() implements Mismatch {}

    /**
     * The reference's refusal of a value outside its schema: of a scale bound outside {@code 0..Json.MAX_SCALE}
     * ({@code Json.parse}), or of a typed value.
     *
     * @param reason why it does not fit
     */
    record Schema(SchemaReason reason) implements Mismatch {}
  }

  /** {@code UnexpectedEnd}. */
  record UnexpectedEnd(long offset) implements CanonicalError {
    @Override
    public Kind kind() {
      return Kind.UNEXPECTED_END;
    }
  }

  /** {@code TrailingBytes}. */
  record TrailingBytes(long offset) implements CanonicalError {
    @Override
    public Kind kind() {
      return Kind.TRAILING_BYTES;
    }
  }

  /** {@code DepthExceeded}. */
  record DepthExceeded(long limit) implements CanonicalError {
    @Override
    public Kind kind() {
      return Kind.DEPTH_EXCEEDED;
    }
  }

  /** {@code NonCanonical}. */
  record NonCanonical(long offset, NonCanonicalReason reason) implements CanonicalError {
    @Override
    public Kind kind() {
      return Kind.NON_CANONICAL;
    }
  }

  /** {@code Unsupported}. */
  record Unsupported(long offset, UnsupportedItem item) implements CanonicalError {
    @Override
    public Kind kind() {
      return Kind.UNSUPPORTED;
    }
  }

  /** {@code InvalidUtf8}. */
  record InvalidUtf8(long offset) implements CanonicalError {
    @Override
    public Kind kind() {
      return Kind.INVALID_UTF8;
    }
  }

  /** The kinds of {@code CanonicalError}, in the order the schema lists them. */
  enum Kind {
    /** {@code UnpairedSurrogate}. */
    UNPAIRED_SURROGATE("UnpairedSurrogate"),
    /** {@code DuplicateKey}. */
    DUPLICATE_KEY("DuplicateKey"),
    /** {@code RationalTooWide}. */
    RATIONAL_TOO_WIDE("RationalTooWide"),
    /** {@code IntegerTooWide}. */
    INTEGER_TOO_WIDE("IntegerTooWide"),
    /** {@code JsonSyntax}. */
    JSON_SYNTAX("JsonSyntax"),
    /** {@code InvalidNumber}. */
    INVALID_NUMBER("InvalidNumber"),
    /** {@code NotJsonRepresentable}. */
    NOT_JSON_REPRESENTABLE("NotJsonRepresentable"),
    /** {@code TypeMismatch}: a null argument, a zero denominator, or a value outside its schema. */
    TYPE_MISMATCH("TypeMismatch"),
    /** {@code UnexpectedEnd}. */
    UNEXPECTED_END("UnexpectedEnd"),
    /** {@code TrailingBytes}. */
    TRAILING_BYTES("TrailingBytes"),
    /** {@code DepthExceeded}. */
    DEPTH_EXCEEDED("DepthExceeded"),
    /** {@code NonCanonical}. */
    NON_CANONICAL("NonCanonical"),
    /** {@code Unsupported}. */
    UNSUPPORTED("Unsupported"),
    /** {@code InvalidUtf8}. */
    INVALID_UTF8("InvalidUtf8");

    private final String wire;

    Kind(String wire) {
      this.wire = wire;
    }

    /**
     * The kind's name as the schema and the vectors write it: for presentation and the wire, never to branch on.
     *
     * @return the wire name
     */
    public String wire() {
      return wire;
    }
  }
}
