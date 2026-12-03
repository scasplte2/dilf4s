package xyz.kd5ujc.dilf4s.error;

/** A versioned trie refusal ({@code docs/specs/versioned-trie.md}), versions named by their keys' hex, or a null argument ({@link TypeMismatch}). */
public sealed interface VersionedTrieError
  permits
    VersionedTrieError.Key,
    VersionedTrieError.InvalidVersion,
    VersionedTrieError.Empty,
    VersionedTrieError.VersionNotIncreasing,
    VersionedTrieError.VersionConflict,
    VersionedTrieError.CommitRewrite,
    VersionedTrieError.NotRetained,
    VersionedTrieError.UnknownVersion,
    VersionedTrieError.RootMismatch,
    VersionedTrieError.NotCovered,
    VersionedTrieError.Malformed,
    VersionedTrieError.TooLarge,
    VersionedTrieError.TooDeep,
    VersionedTrieError.Store,
    VersionedTrieError.Trie,
    VersionedTrieError.TypeMismatch {

  /**
   * The kind.
   *
   * @return the kind, whose {@link Kind#wire()} is the name the schema and the vectors give it
   */
  Kind kind();

  /** {@code Key}. */
  record Key(StateKeyError error) implements VersionedTrieError {
    @Override
    public Kind kind() {
      return Kind.KEY;
    }
  }

  /** {@code InvalidVersion}. */
  record InvalidVersion(String reason) implements VersionedTrieError {
    @Override
    public Kind kind() {
      return Kind.INVALID_VERSION;
    }
  }

  /** {@code Empty}. */
  record Empty() implements VersionedTrieError {
    @Override
    public Kind kind() {
      return Kind.EMPTY;
    }
  }

  /** {@code VersionNotIncreasing}. */
  record VersionNotIncreasing(String head, String next) implements VersionedTrieError {
    @Override
    public Kind kind() {
      return Kind.VERSION_NOT_INCREASING;
    }
  }

  /** {@code VersionConflict}. */
  record VersionConflict(java.util.Optional<String> expected, java.util.Optional<String> actual) implements VersionedTrieError {
    @Override
    public Kind kind() {
      return Kind.VERSION_CONFLICT;
    }
  }

  /** {@code CommitRewrite}. */
  record CommitRewrite(String version) implements VersionedTrieError {
    @Override
    public Kind kind() {
      return Kind.COMMIT_REWRITE;
    }
  }

  /** {@code NotRetained}. */
  record NotRetained(String version) implements VersionedTrieError {
    @Override
    public Kind kind() {
      return Kind.NOT_RETAINED;
    }
  }

  /** {@code UnknownVersion}. */
  record UnknownVersion(String version) implements VersionedTrieError {
    @Override
    public Kind kind() {
      return Kind.UNKNOWN_VERSION;
    }
  }

  /** {@code RootMismatch}. */
  record RootMismatch(RootComponent component, String expected, String computed) implements VersionedTrieError {
    @Override
    public Kind kind() {
      return Kind.ROOT_MISMATCH;
    }
  }

  /** {@code NotCovered}. */
  record NotCovered(String what) implements VersionedTrieError {
    @Override
    public Kind kind() {
      return Kind.NOT_COVERED;
    }
  }

  /** {@code Malformed}. */
  record Malformed(String reason) implements VersionedTrieError {
    @Override
    public Kind kind() {
      return Kind.MALFORMED;
    }
  }

  /** {@code TooLarge}. */
  record TooLarge(String what, long limit) implements VersionedTrieError {
    @Override
    public Kind kind() {
      return Kind.TOO_LARGE;
    }
  }

  /** {@code TooDeep}. */
  record TooDeep(String what, long depth, long limit) implements VersionedTrieError {
    @Override
    public Kind kind() {
      return Kind.TOO_DEEP;
    }
  }

  /** {@code Store}. */
  record Store(StoreError error) implements VersionedTrieError {
    @Override
    public Kind kind() {
      return Kind.STORE;
    }
  }

  /** {@code Trie}. */
  record Trie(TrieError error) implements VersionedTrieError {
    @Override
    public Kind kind() {
      return Kind.TRIE;
    }
  }

  /**
   * {@code TypeMismatch}: a null argument.
   *
   * @param argument the argument that was null
   */
  record TypeMismatch(Argument argument) implements VersionedTrieError {
    @Override
    public Kind kind() {
      return Kind.TYPE_MISMATCH;
    }
  }

  /** The kinds of {@code VersionedTrieError}, in the order the schema lists them. */
  enum Kind {
    /** {@code Key}. */
    KEY("Key"),
    /** {@code InvalidVersion}. */
    INVALID_VERSION("InvalidVersion"),
    /** {@code Empty}. */
    EMPTY("Empty"),
    /** {@code VersionNotIncreasing}. */
    VERSION_NOT_INCREASING("VersionNotIncreasing"),
    /** {@code VersionConflict}. */
    VERSION_CONFLICT("VersionConflict"),
    /** {@code CommitRewrite}. */
    COMMIT_REWRITE("CommitRewrite"),
    /** {@code NotRetained}. */
    NOT_RETAINED("NotRetained"),
    /** {@code UnknownVersion}. */
    UNKNOWN_VERSION("UnknownVersion"),
    /** {@code RootMismatch}. */
    ROOT_MISMATCH("RootMismatch"),
    /** {@code NotCovered}. */
    NOT_COVERED("NotCovered"),
    /** {@code Malformed}. */
    MALFORMED("Malformed"),
    /** {@code TooLarge}. */
    TOO_LARGE("TooLarge"),
    /** {@code TooDeep}. */
    TOO_DEEP("TooDeep"),
    /** {@code Store}. */
    STORE("Store"),
    /** {@code Trie}. */
    TRIE("Trie"),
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
