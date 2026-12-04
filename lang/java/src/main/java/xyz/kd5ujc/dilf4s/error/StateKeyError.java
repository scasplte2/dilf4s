package xyz.kd5ujc.dilf4s.error;

/** Why a state key or namespace was refused ({@code docs/specs/versioned-trie.md} section 2), or a null argument ({@link TypeMismatch}). */
public sealed interface StateKeyError
  permits
    StateKeyError.Empty,
    StateKeyError.TooLong,
    StateKeyError.NotUtf8,
    StateKeyError.TooManySegments,
    StateKeyError.InvalidSegment,
    StateKeyError.SegmentTooLong,
    StateKeyError.NamespaceFull,
    StateKeyError.TypeMismatch {

  /**
   * The kind.
   *
   * @return the kind, whose {@link Kind#wire()} is the name the schema and the vectors give it
   */
  Kind kind();

  /** {@code Empty}. */
  record Empty() implements StateKeyError {
    @Override
    public Kind kind() {
      return Kind.EMPTY;
    }
  }

  /** {@code TooLong}. */
  record TooLong(long limit) implements StateKeyError {
    @Override
    public Kind kind() {
      return Kind.TOO_LONG;
    }
  }

  /** {@code NotUtf8}. */
  record NotUtf8() implements StateKeyError {
    @Override
    public Kind kind() {
      return Kind.NOT_UTF8;
    }
  }

  /** {@code TooManySegments}. */
  record TooManySegments(Preview key, long limit) implements StateKeyError {
    @Override
    public Kind kind() {
      return Kind.TOO_MANY_SEGMENTS;
    }
  }

  /** {@code InvalidSegment}. */
  record InvalidSegment(Preview key, long segment) implements StateKeyError {
    @Override
    public Kind kind() {
      return Kind.INVALID_SEGMENT;
    }
  }

  /** {@code SegmentTooLong}. */
  record SegmentTooLong(Preview key, long segment, long limit) implements StateKeyError {
    @Override
    public Kind kind() {
      return Kind.SEGMENT_TOO_LONG;
    }
  }

  /** {@code NamespaceFull}. */
  record NamespaceFull(Preview namespace) implements StateKeyError {
    @Override
    public Kind kind() {
      return Kind.NAMESPACE_FULL;
    }
  }

  /**
   * {@code TypeMismatch}: a null argument, or a null element or component of one: the schema's {@code ArgumentType}
   * (its wire form is {@code canonical-error}'s {@code TypeMismatch} holding it, as each SDK refuses an argument not
   * of its host type).
   *
   * @param reason the argument's host type and position, and the null element's index
   */
  record TypeMismatch(SchemaReason.ArgumentType reason) implements StateKeyError {
    @Override
    public Kind kind() {
      return Kind.TYPE_MISMATCH;
    }
  }

  /** The kinds of {@code StateKeyError}, in the order the schema lists them. */
  enum Kind {
    /** {@code Empty}. */
    EMPTY("Empty"),
    /** {@code TooLong}. */
    TOO_LONG("TooLong"),
    /** {@code NotUtf8}. */
    NOT_UTF8("NotUtf8"),
    /** {@code TooManySegments}. */
    TOO_MANY_SEGMENTS("TooManySegments"),
    /** {@code InvalidSegment}. */
    INVALID_SEGMENT("InvalidSegment"),
    /** {@code SegmentTooLong}. */
    SEGMENT_TOO_LONG("SegmentTooLong"),
    /** {@code NamespaceFull}. */
    NAMESPACE_FULL("NamespaceFull"),
    /** {@code TypeMismatch}: a null argument ({@link SchemaReason.ArgumentType}). */
    TYPE_MISMATCH("TypeMismatch");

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
