package xyz.kd5ujc.dilf4s.error;

/** A BN254 operation's refusal ({@code docs/specs/zk.md} section 1), or a null argument ({@link TypeMismatch}). */
public sealed interface ZkError
  permits
    ZkError.Malformed,
    ZkError.InvalidPoint,
    ZkError.TypeMismatch {

  /**
   * The kind.
   *
   * @return the kind, whose {@link Kind#wire()} is the name the schema and the vectors give it
   */
  Kind kind();

  /** {@code Malformed}. */
  record Malformed(String reason) implements ZkError {
    @Override
    public Kind kind() {
      return Kind.MALFORMED;
    }
  }

  /** {@code InvalidPoint}. */
  record InvalidPoint(String reason) implements ZkError {
    @Override
    public Kind kind() {
      return Kind.INVALID_POINT;
    }
  }

  /**
   * {@code TypeMismatch}: a null argument.
   *
   * @param argument the argument that was null
   */
  record TypeMismatch(Argument argument) implements ZkError {
    @Override
    public Kind kind() {
      return Kind.TYPE_MISMATCH;
    }
  }

  /** The kinds of {@code ZkError}, in the order the schema lists them. */
  enum Kind {
    /** {@code Malformed}. */
    MALFORMED("Malformed"),
    /** {@code InvalidPoint}. */
    INVALID_POINT("InvalidPoint"),
    /** {@code TypeMismatch}: a null argument. */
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
