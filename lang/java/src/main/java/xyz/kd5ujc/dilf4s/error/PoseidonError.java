package xyz.kd5ujc.dilf4s.error;

/** Why Poseidon hashing or a field element was refused, or a null argument ({@link TypeMismatch}). */
public sealed interface PoseidonError
  permits
    PoseidonError.InputCount,
    PoseidonError.NonCanonical,
    PoseidonError.TypeMismatch {

  /**
   * The kind.
   *
   * @return the kind, whose {@link Kind#wire()} is the name the schema and the vectors give it
   */
  Kind kind();

  /** {@code InputCount}. */
  record InputCount(long count, long max) implements PoseidonError {
    @Override
    public Kind kind() {
      return Kind.INPUT_COUNT;
    }
  }

  /**
   * {@code NonCanonical}: a value outside {@code [0, r)}, by its sign and bit length ({@code docs/specs/conformance.md}
   * section 8), never its digits.
   *
   * @param negative whether the value is negative
   * @param bits its magnitude's bit length
   */
  record NonCanonical(boolean negative, long bits) implements PoseidonError {
    @Override
    public Kind kind() {
      return Kind.NON_CANONICAL;
    }
  }

  /**
   * {@code TypeMismatch}: a null argument, or a null element or component of one: the schema's {@code ArgumentType}
   * (its wire form is {@code canonical-error}'s {@code TypeMismatch} holding it, as each SDK refuses an argument not
   * of its host type).
   *
   * @param reason the argument's host type and position, and the null element's index
   */
  record TypeMismatch(SchemaReason.ArgumentType reason) implements PoseidonError {
    @Override
    public Kind kind() {
      return Kind.TYPE_MISMATCH;
    }
  }

  /** The kinds of {@code PoseidonError}, in the order the schema lists them. */
  enum Kind {
    /** {@code InputCount}. */
    INPUT_COUNT("InputCount"),
    /** {@code NonCanonical}. */
    NON_CANONICAL("NonCanonical"),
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
