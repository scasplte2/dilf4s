package xyz.kd5ujc.dilf4s.error;

/** Malformed sigma input ({@code docs/specs/sigma.md} section 6), or a null argument ({@link TypeMismatch}). A well-formed proof that fails is {@code false}, never one of these. */
public sealed interface SigmaError
  permits
    SigmaError.InvalidProposition,
    SigmaError.InvalidPoint,
    SigmaError.ProofLength,
    SigmaError.ResponseOutOfRange,
    SigmaError.TypeMismatch {

  /**
   * The kind.
   *
   * @return the kind, whose {@link Kind#wire()} is the name the schema and the vectors give it
   */
  Kind kind();

  /** {@code InvalidProposition}. */
  record InvalidProposition(String reason) implements SigmaError {
    @Override
    public Kind kind() {
      return Kind.INVALID_PROPOSITION;
    }
  }

  /** {@code InvalidPoint}. */
  record InvalidPoint(String what, String reason) implements SigmaError {
    @Override
    public Kind kind() {
      return Kind.INVALID_POINT;
    }
  }

  /** {@code ProofLength}. */
  record ProofLength(long expected, long actual) implements SigmaError {
    @Override
    public Kind kind() {
      return Kind.PROOF_LENGTH;
    }
  }

  /** {@code ResponseOutOfRange}. */
  record ResponseOutOfRange() implements SigmaError {
    @Override
    public Kind kind() {
      return Kind.RESPONSE_OUT_OF_RANGE;
    }
  }

  /**
   * {@code TypeMismatch}: a null argument.
   *
   * @param argument the argument that was null
   */
  record TypeMismatch(Argument argument) implements SigmaError {
    @Override
    public Kind kind() {
      return Kind.TYPE_MISMATCH;
    }
  }

  /** The kinds of {@code SigmaError}, in the order the schema lists them. */
  enum Kind {
    /** {@code InvalidProposition}. */
    INVALID_PROPOSITION("InvalidProposition"),
    /** {@code InvalidPoint}. */
    INVALID_POINT("InvalidPoint"),
    /** {@code ProofLength}. */
    PROOF_LENGTH("ProofLength"),
    /** {@code ResponseOutOfRange}. */
    RESPONSE_OUT_OF_RANGE("ResponseOutOfRange"),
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
