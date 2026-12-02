package xyz.kd5ujc.dilf4s.error;

/** Why a value was not encoded, hashed or committed: its encoding passes the limit, or the argument was null. */
public sealed interface EncodeError permits EncodeError.TooLarge, EncodeError.TypeMismatch {

  /**
   * The kind.
   *
   * @return the kind, whose {@link Kind#wire()} is the name the vectors give it
   */
  Kind kind();

  /**
   * {@code TooLarge}: an encoding longer than a byte limit, by the limit as applied, never how far past it the output
   * would go ({@code docs/specs/conformance.md} section 3).
   *
   * @param limit the limit, in bytes
   */
  record TooLarge(long limit) implements EncodeError {
    @Override
    public Kind kind() {
      return Kind.TOO_LARGE;
    }
  }

  /**
   * {@code TypeMismatch}: a null argument.
   *
   * @param argument the argument that was null
   */
  record TypeMismatch(Argument argument) implements EncodeError {
    @Override
    public Kind kind() {
      return Kind.TYPE_MISMATCH;
    }
  }

  /** The kinds of {@code EncodeError}. */
  enum Kind {
    /** {@code TooLarge}. */
    TOO_LARGE("TooLarge"),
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
