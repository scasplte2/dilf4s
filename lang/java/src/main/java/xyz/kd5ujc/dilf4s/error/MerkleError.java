package xyz.kd5ujc.dilf4s.error;

/** A Merkle refusal ({@code docs/specs/merkle.md}), or a null argument ({@link TypeMismatch}). */
public sealed interface MerkleError
  permits
    MerkleError.IndexOutOfRange,
    MerkleError.InvalidSizes,
    MerkleError.InvalidProof,
    MerkleError.RootMismatch,
    MerkleError.Encoding,
    MerkleError.TooLarge,
    MerkleError.TypeMismatch {

  /**
   * The kind.
   *
   * @return the kind, whose {@link Kind#wire()} is the name the schema and the vectors give it
   */
  Kind kind();

  /** {@code IndexOutOfRange}. */
  record IndexOutOfRange(java.math.BigInteger index, java.math.BigInteger size) implements MerkleError {
    @Override
    public Kind kind() {
      return Kind.INDEX_OUT_OF_RANGE;
    }
  }

  /** {@code InvalidSizes}. */
  record InvalidSizes(java.math.BigInteger oldSize, java.math.BigInteger newSize) implements MerkleError {
    @Override
    public Kind kind() {
      return Kind.INVALID_SIZES;
    }
  }

  /** {@code InvalidProof}. */
  record InvalidProof(String reason) implements MerkleError {
    @Override
    public Kind kind() {
      return Kind.INVALID_PROOF;
    }
  }

  /** {@code RootMismatch}. */
  record RootMismatch(String expected, String computed) implements MerkleError {
    @Override
    public Kind kind() {
      return Kind.ROOT_MISMATCH;
    }
  }

  /** {@code Encoding}. */
  record Encoding(String reason) implements MerkleError {
    @Override
    public Kind kind() {
      return Kind.ENCODING;
    }
  }

  /** {@code TooLarge}. */
  record TooLarge(long limit) implements MerkleError {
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
  record TypeMismatch(Argument argument) implements MerkleError {
    @Override
    public Kind kind() {
      return Kind.TYPE_MISMATCH;
    }
  }

  /** The kinds of {@code MerkleError}, in the order the schema lists them. */
  enum Kind {
    /** {@code IndexOutOfRange}. */
    INDEX_OUT_OF_RANGE("IndexOutOfRange"),
    /** {@code InvalidSizes}. */
    INVALID_SIZES("InvalidSizes"),
    /** {@code InvalidProof}. */
    INVALID_PROOF("InvalidProof"),
    /** {@code RootMismatch}. */
    ROOT_MISMATCH("RootMismatch"),
    /** {@code Encoding}. */
    ENCODING("Encoding"),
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
