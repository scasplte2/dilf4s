package xyz.kd5ujc.dilf4s.error;

/** A Groth16 refusal ({@code docs/specs/zk.md} section 2), or a null argument ({@link TypeMismatch}). */
public sealed interface Groth16Error
  permits
    Groth16Error.Malformed,
    Groth16Error.InvalidProof,
    Groth16Error.PairingCheckFailed,
    Groth16Error.Rejected,
    Groth16Error.TypeMismatch {

  /**
   * The kind.
   *
   * @return the kind, whose {@link Kind#wire()} is the name the schema and the vectors give it
   */
  Kind kind();

  /** {@code Malformed}. */
  record Malformed(String reason) implements Groth16Error {
    @Override
    public Kind kind() {
      return Kind.MALFORMED;
    }
  }

  /** {@code InvalidProof}. */
  record InvalidProof(String reason) implements Groth16Error {
    @Override
    public Kind kind() {
      return Kind.INVALID_PROOF;
    }
  }

  /** {@code PairingCheckFailed}. */
  record PairingCheckFailed() implements Groth16Error {
    @Override
    public Kind kind() {
      return Kind.PAIRING_CHECK_FAILED;
    }
  }

  /** {@code Rejected}. */
  record Rejected(String reason) implements Groth16Error {
    @Override
    public Kind kind() {
      return Kind.REJECTED;
    }
  }

  /**
   * {@code TypeMismatch}: a null argument.
   *
   * @param argument the argument that was null
   */
  record TypeMismatch(Argument argument) implements Groth16Error {
    @Override
    public Kind kind() {
      return Kind.TYPE_MISMATCH;
    }
  }

  /** The kinds of {@code Groth16Error}, in the order the schema lists them. */
  enum Kind {
    /** {@code Malformed}. */
    MALFORMED("Malformed"),
    /** {@code InvalidProof}. */
    INVALID_PROOF("InvalidProof"),
    /** {@code PairingCheckFailed}. */
    PAIRING_CHECK_FAILED("PairingCheckFailed"),
    /** {@code Rejected}. */
    REJECTED("Rejected"),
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
