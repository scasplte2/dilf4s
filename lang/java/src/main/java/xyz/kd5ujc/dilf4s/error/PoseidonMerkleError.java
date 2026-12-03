package xyz.kd5ujc.dilf4s.error;

/** A Poseidon Merkle tree refusal, or a null argument ({@link TypeMismatch}). */
public sealed interface PoseidonMerkleError
  permits
    PoseidonMerkleError.Position,
    PoseidonMerkleError.Depth,
    PoseidonMerkleError.OccupiedPosition,
    PoseidonMerkleError.Encoding,
    PoseidonMerkleError.DepthMismatch,
    PoseidonMerkleError.TypeMismatch {

  /**
   * The kind.
   *
   * @return the kind, whose {@link Kind#wire()} is the name the schema and the vectors give it
   */
  Kind kind();

  /** {@code Position}. */
  record Position(long positionBits, long depth) implements PoseidonMerkleError {
    @Override
    public Kind kind() {
      return Kind.POSITION;
    }
  }

  /** {@code Depth}. */
  record Depth(long depth) implements PoseidonMerkleError {
    @Override
    public Kind kind() {
      return Kind.DEPTH;
    }
  }

  /** {@code OccupiedPosition}. */
  record OccupiedPosition(long positionBits) implements PoseidonMerkleError {
    @Override
    public Kind kind() {
      return Kind.OCCUPIED_POSITION;
    }
  }

  /** {@code Encoding}. */
  record Encoding(String reason) implements PoseidonMerkleError {
    @Override
    public Kind kind() {
      return Kind.ENCODING;
    }
  }

  /** {@code DepthMismatch}: a proof of {@code actual} siblings, where the verifier's depth is {@code expected}. */
  record DepthMismatch(long expected, long actual) implements PoseidonMerkleError {
    @Override
    public Kind kind() {
      return Kind.DEPTH_MISMATCH;
    }
  }

  /**
   * {@code TypeMismatch}: a null argument.
   *
   * @param argument the argument that was null
   */
  record TypeMismatch(Argument argument) implements PoseidonMerkleError {
    @Override
    public Kind kind() {
      return Kind.TYPE_MISMATCH;
    }
  }

  /** The kinds of {@code PoseidonMerkleError}, in the order the schema lists them. */
  enum Kind {
    /** {@code Position}. */
    POSITION("Position"),
    /** {@code Depth}. */
    DEPTH("Depth"),
    /** {@code OccupiedPosition}. */
    OCCUPIED_POSITION("OccupiedPosition"),
    /** {@code Encoding}. */
    ENCODING("Encoding"),
    /** {@code DepthMismatch}. */
    DEPTH_MISMATCH("DepthMismatch"),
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
