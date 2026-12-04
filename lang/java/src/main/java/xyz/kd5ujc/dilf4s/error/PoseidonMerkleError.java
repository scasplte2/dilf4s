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

  /**
   * {@code Position}: a position outside the tree, by its sign and bit length ({@code docs/specs/conformance.md} section
   * 8), never its value.
   *
   * @param negative whether the position is negative
   * @param positionBits its magnitude's bit length
   * @param depth the number of siblings, or the tree's depth
   */
  record Position(boolean negative, long positionBits, long depth) implements PoseidonMerkleError {
    @Override
    public Kind kind() {
      return Kind.POSITION;
    }
  }

  /**
   * {@code Depth}: a tree depth outside {@code 1..MAX_DEPTH}, by the asked depth's sign and bit length ({@code
   * docs/specs/conformance.md} section 8), never its value.
   *
   * @param negative whether the depth asked for is negative
   * @param depthBits its magnitude's bit length
   */
  record Depth(boolean negative, long depthBits) implements PoseidonMerkleError {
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

  /** {@code Encoding}: a proof that does not decode, or an element outside {@code [0, r)}, by its typed reason. */
  record Encoding(EncodingReason reason) implements PoseidonMerkleError {
    @Override
    public Kind kind() {
      return Kind.ENCODING;
    }

    /**
     * The refusal, for presentation.
     *
     * @return the message
     */
    public String message() {
      return reason.message();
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
   * {@code TypeMismatch}: a null argument, or a null element or component of one: the schema's {@code ArgumentType}
   * (its wire form is {@code canonical-error}'s {@code TypeMismatch} holding it, as each SDK refuses an argument not
   * of its host type).
   *
   * @param reason the argument's host type and position, and the null element's index
   */
  record TypeMismatch(SchemaReason.ArgumentType reason) implements PoseidonMerkleError {
    @Override
    public Kind kind() {
      return Kind.TYPE_MISMATCH;
    }
  }

  /** Which field element was refused. */
  sealed interface ElementSubject permits ElementSubject.Sibling, ElementSubject.Leaf, ElementSubject.Root, ElementSubject.Entry {

    /**
     * Its name, for presentation.
     *
     * @return the label
     */
    String label();

    /** A proof's sibling, by its index. */
    record Sibling(int index) implements ElementSubject {
      @Override
      public String label() {
        return "sibling " + index;
      }
    }

    /** The leaf a proof is checked for. */
    record Leaf() implements ElementSubject {
      @Override
      public String label() {
        return "the leaf";
      }
    }

    /** The trusted root. */
    record Root() implements ElementSubject {
      @Override
      public String label() {
        return "the root";
      }
    }

    /** A tree entry's leaf, by the entry's index. */
    record Entry(int index) implements ElementSubject {
      @Override
      public String label() {
        return "leaf " + index;
      }
    }
  }

  /** A proof that does not decode, or an element outside {@code [0, r)}. */
  sealed interface EncodingReason permits EncodingReason.Canonical, EncodingReason.Decode, EncodingReason.ProofWeight, EncodingReason.Element {

    /**
     * The refusal, for presentation.
     *
     * @return the message
     */
    String message();

    /** A proof the codec cannot encode, with the codec's refusal. */
    record Canonical(CanonicalError cause) implements EncodingReason {
      @Override
      public String message() {
        return "the proof does not encode: " + cause;
      }
    }

    /** A proof the codec cannot decode, with the decoder's refusal. */
    record Decode(DecodeFailure cause) implements EncodingReason {
      @Override
      public String message() {
        return cause.message();
      }
    }

    /** A proof heavier than {@code limit}, refused before it is decoded. */
    record ProofWeight(long limit) implements EncodingReason {
      @Override
      public String message() {
        return "the input weighs over " + limit;
      }
    }

    /** A value that is not a field element: named by its subject, its value only by the cause's bit length. */
    record Element(ElementSubject subject, PoseidonError cause) implements EncodingReason {
      @Override
      public String message() {
        return switch (cause) {
          case PoseidonError.NonCanonical c -> subject.label() + " is outside [0, r) (" + (c.negative() ? "negative, " : "") + c.bits() + " bits)";
          case PoseidonError.InputCount c -> subject.label() + ": " + c.count() + " inputs, not 1.." + c.max();
          case PoseidonError.TypeMismatch c -> subject.label() + ": " + c;
        };
      }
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
