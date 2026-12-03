package xyz.kd5ujc.dilf4s.error;

/** A trie refusal ({@code docs/specs/trie.md}), or a null argument ({@link TypeMismatch}). */
public sealed interface TrieError
  permits
    TrieError.InvalidKey,
    TrieError.MissingNode,
    TrieError.InvalidNode,
    TrieError.InvalidProof,
    TrieError.RootMismatch,
    TrieError.Encoding,
    TrieError.NotCovered,
    TrieError.TooLarge,
    TrieError.TypeMismatch {

  /**
   * The kind.
   *
   * @return the kind, whose {@link Kind#wire()} is the name the schema and the vectors give it
   */
  Kind kind();

  /** {@code InvalidKey}. */
  record InvalidKey(String reason) implements TrieError {
    @Override
    public Kind kind() {
      return Kind.INVALID_KEY;
    }
  }

  /** {@code MissingNode}. */
  record MissingNode(String hash) implements TrieError {
    @Override
    public Kind kind() {
      return Kind.MISSING_NODE;
    }
  }

  /** {@code InvalidNode}. */
  record InvalidNode(String reason) implements TrieError {
    @Override
    public Kind kind() {
      return Kind.INVALID_NODE;
    }
  }

  /** {@code InvalidProof}. */
  record InvalidProof(String reason) implements TrieError {
    @Override
    public Kind kind() {
      return Kind.INVALID_PROOF;
    }
  }

  /** {@code RootMismatch}. */
  record RootMismatch(String expected, String computed) implements TrieError {
    @Override
    public Kind kind() {
      return Kind.ROOT_MISMATCH;
    }
  }

  /** {@code Encoding}. */
  record Encoding(String reason) implements TrieError {
    @Override
    public Kind kind() {
      return Kind.ENCODING;
    }
  }

  /** {@code NotCovered}. */
  record NotCovered(String what) implements TrieError {
    @Override
    public Kind kind() {
      return Kind.NOT_COVERED;
    }
  }

  /** {@code TooLarge}. */
  record TooLarge(long limit) implements TrieError {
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
  record TypeMismatch(Argument argument) implements TrieError {
    @Override
    public Kind kind() {
      return Kind.TYPE_MISMATCH;
    }
  }

  /** The kinds of {@code TrieError}, in the order the schema lists them. */
  enum Kind {
    /** {@code InvalidKey}. */
    INVALID_KEY("InvalidKey"),
    /** {@code MissingNode}. */
    MISSING_NODE("MissingNode"),
    /** {@code InvalidNode}. */
    INVALID_NODE("InvalidNode"),
    /** {@code InvalidProof}. */
    INVALID_PROOF("InvalidProof"),
    /** {@code RootMismatch}. */
    ROOT_MISMATCH("RootMismatch"),
    /** {@code Encoding}. */
    ENCODING("Encoding"),
    /** {@code NotCovered}. */
    NOT_COVERED("NotCovered"),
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
