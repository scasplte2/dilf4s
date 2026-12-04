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

  /** {@code InvalidKey}: a key, or a key mode, invalid for the mode's limits. */
  record InvalidKey(KeyReason reason) implements TrieError {
    @Override
    public Kind kind() {
      return Kind.INVALID_KEY;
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

  /** {@code MissingNode}: no node under {@code hash}, the hex of its digest. */
  record MissingNode(String hash) implements TrieError {
    @Override
    public Kind kind() {
      return Kind.MISSING_NODE;
    }
  }

  /** {@code InvalidNode}: a node that breaks the branch invariant. */
  record InvalidNode(NodeReason reason) implements TrieError {
    @Override
    public Kind kind() {
      return Kind.INVALID_NODE;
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

  /** {@code InvalidProof}: a partial trie that breaks the mode's structural rules. */
  record InvalidProof(ProofReason reason) implements TrieError {
    @Override
    public Kind kind() {
      return Kind.INVALID_PROOF;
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

  /** {@code RootMismatch}: the trusted root and the proof's, as the hex of their digests. */
  record RootMismatch(String expected, String computed) implements TrieError {
    @Override
    public Kind kind() {
      return Kind.ROOT_MISMATCH;
    }
  }

  /** {@code Encoding}: records, segments, digests or arguments that do not decode, by the typed reason. */
  record Encoding(EncodingReason reason) implements TrieError {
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

  /** {@code NotCovered}: what a verified proof was asked that it does not reach. */
  record NotCovered(Query query) implements TrieError {
    @Override
    public Kind kind() {
      return Kind.NOT_COVERED;
    }

    /**
     * The refusal, for presentation.
     *
     * @return the message
     */
    public String message() {
      return query.label();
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
   * {@code TypeMismatch}: a null argument, or a null element or component of one: the schema's {@code ArgumentType}
   * (its wire form is {@code canonical-error}'s {@code TypeMismatch} holding it, as each SDK refuses an argument not
   * of its host type).
   *
   * @param reason the argument's host type and position, and the null element's index
   */
  record TypeMismatch(SchemaReason.ArgumentType reason) implements TrieError {
    @Override
    public Kind kind() {
      return Kind.TYPE_MISMATCH;
    }
  }

  /** A trie's key mode, as a refusal names it. */
  sealed interface KeyMode permits KeyMode.Fixed, KeyMode.Variable {

    /**
     * Its name, for presentation.
     *
     * @return the label
     */
    String label();

    /** Keys of exactly {@code bytes} bytes. */
    record Fixed(int bytes) implements KeyMode {
      @Override
      public String label() {
        return "Fixed(" + bytes + ")";
      }
    }

    /** Keys of at most {@code maxBytes} bytes. */
    record Variable(int maxBytes) implements KeyMode {
      @Override
      public String label() {
        return "Variable(" + maxBytes + ")";
      }
    }
  }

  /** A key, or a key mode, invalid for the mode's limits. */
  sealed interface KeyReason
    permits KeyReason.FixedLength, KeyReason.VariableLength, KeyReason.FixedWidth, KeyReason.VariableWidth, KeyReason.StoreMode {

    /**
     * The refusal, for presentation.
     *
     * @return the message
     */
    String message();

    /** A key of {@code actual} bytes under {@code fixed(bytes)}. */
    record FixedLength(int bytes, long actual) implements KeyReason {
      @Override
      public String message() {
        return "fixed(" + bytes + ") mode needs " + bytes + "-byte keys, got " + actual;
      }
    }

    /** A key of {@code actual} bytes under {@code variable(maxBytes)}. */
    record VariableLength(int maxBytes, long actual) implements KeyReason {
      @Override
      public String message() {
        return "variable(" + maxBytes + ") mode allows at most " + maxBytes + " bytes, got " + actual;
      }
    }

    /** {@code fixed(bytes)} outside {@code 1..maximum}. */
    record FixedWidth(int bytes, int maximum) implements KeyReason {
      @Override
      public String message() {
        return "fixed key length must be 1.." + maximum;
      }
    }

    /** {@code variable(maxBytes)} outside {@code 0..maximum}. */
    record VariableWidth(int maxBytes, int maximum) implements KeyReason {
      @Override
      public String message() {
        return "variable key limit must be 0.." + maximum;
      }
    }

    /** A trie restored into a store of another mode. */
    record StoreMode(KeyMode store, KeyMode trie) implements KeyReason {
      @Override
      public String message() {
        return "a " + store.label() + " store cannot hold a " + trie.label() + " trie";
      }
    }
  }

  /** A node that breaks the branch invariant: no reference reader produces one. */
  enum NodeReason {
    /** A branch with fewer than two children and no value. */
    BRANCH_CHILDREN("a branch needs two children, or one child and a value");

    private final String message;

    NodeReason(String message) {
      this.message = message;
    }

    /**
     * The refusal, for presentation.
     *
     * @return the message
     */
    public String message() {
      return message;
    }
  }

  /** A partial trie that breaks the mode's structural rules ({@code docs/specs/trie.md} section 4 step 2). */
  sealed interface ProofReason
    permits ProofReason.LeafEnd, ProofReason.BranchChildren, ProofReason.BranchValue, ProofReason.BranchDepth, ProofReason.IncompleteListing {

    /**
     * The refusal, for presentation.
     *
     * @return the message
     */
    String message();

    /** A leaf ending at {@code bit} (saturated at {@link Long#MAX_VALUE}), which is no key length of the mode. */
    record LeafEnd(long bit, KeyMode mode) implements ProofReason {
      @Override
      public String message() {
        return "leaf ends at bit " + bit + ", invalid for " + mode.label();
      }
    }

    /** A branch with fewer than two children and no value, or no child at all. */
    record BranchChildren() implements ProofReason {
      @Override
      public String message() {
        return "branch needs two children, or one child and a value";
      }
    }

    /** A branch value at {@code bit} (where its segment ends, saturated), where the mode holds none. */
    record BranchValue(long bit, KeyMode mode) implements ProofReason {
      @Override
      public String message() {
        return "branch value at bit " + bit + " is invalid for " + mode.label();
      }
    }

    /** A branch at {@code bit} (where its segment ends, saturated), where the mode's keys have ended. */
    record BranchDepth(long bit, KeyMode mode) implements ProofReason {
      @Override
      public String message() {
        return "branch at bit " + bit + " exceeds " + mode.label();
      }
    }

    /** A trie's own full listing that reaches a stub: its nodes are inconsistent. */
    record IncompleteListing() implements ProofReason {
      @Override
      public String message() {
        return "full listing must cover the trie";
      }
    }
  }

  /** The digest field of a proof record. */
  enum RecordField {
    /** A stub's hash. */
    STUB_HASH("stub hash"),
    /** A leaf's value hash. */
    LEAF_VALUE("leaf value hash"),
    /** A branch's value hash. */
    BRANCH_VALUE("branch value hash");

    private final String label;

    RecordField(String label) {
      this.label = label;
    }

    /**
     * Its name, for presentation.
     *
     * @return the label
     */
    public String label() {
      return label;
    }
  }

  /** Which digest did not decode. */
  sealed interface DigestSubject permits DigestSubject.Root, DigestSubject.Record, DigestSubject.ValueHash {

    /**
     * Its name, for presentation.
     *
     * @return the label
     */
    String label();

    /** The trusted root. */
    record Root() implements DigestSubject {
      @Override
      public String label() {
        return "root";
      }
    }

    /** A proof record's digest, by the record's pre-order index and which field holds it. */
    record Record(int index, RecordField field) implements DigestSubject {
      @Override
      public String label() {
        return "record " + index + "'s " + field.label();
      }
    }

    /** A caller's value hash, by its entry's index. */
    record ValueHash(int index) implements DigestSubject {
      @Override
      public String label() {
        return "value hash " + index;
      }
    }
  }

  /** Records, segments, digests or arguments that do not decode. */
  sealed interface EncodingReason
    permits
      EncodingReason.Canonical,
      EncodingReason.Decode,
      EncodingReason.InvalidDigest,
      EncodingReason.ProofWeight,
      EncodingReason.SegmentLength,
      EncodingReason.SegmentPadding,
      EncodingReason.NullEntryValue,
      EncodingReason.UnfinishedBranches,
      EncodingReason.TrailingRecords,
      EncodingReason.BranchChildren {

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

    /** A digest of the wrong length for the hash, with the hash's refusal. */
    record InvalidDigest(DigestSubject subject, HashError cause) implements EncodingReason {
      @Override
      public String message() {
        return subject.label() + ": " + cause;
      }
    }

    /** A proof heavier than {@code limit}, refused before it is decoded or hashed. */
    record ProofWeight(long limit) implements EncodingReason {
      @Override
      public String message() {
        return "the input weighs over " + limit;
      }
    }

    /** A segment of {@code bits} bits in {@code bytes} bytes, other than {@code ceil(bits / 8)}. */
    record SegmentLength(long bits, long bytes) implements EncodingReason {
      @Override
      public String message() {
        return "segment of " + bits + " bits in " + bytes + " bytes";
      }
    }

    /** A segment whose padding bits are not zero. */
    record SegmentPadding() implements EncodingReason {
      @Override
      public String message() {
        return "segment padding bits must be zero";
      }
    }

    /** A claimed {@code [key, value]} entry whose value is null. */
    record NullEntryValue() implements EncodingReason {
      @Override
      public String message() {
        return "an entry is [key, value], with a value";
      }
    }

    /** Records that end inside a branch. */
    record UnfinishedBranches() implements EncodingReason {
      @Override
      public String message() {
        return "proof ended with unfinished branches";
      }
    }

    /** Records after the proof's root node is complete. */
    record TrailingRecords() implements EncodingReason {
      @Override
      public String message() {
        return "trailing proof records";
      }
    }

    /** A branch record with fewer than two children and no value. */
    record BranchChildren() implements EncodingReason {
      @Override
      public String message() {
        return "branch needs two children, or one child and a value";
      }
    }
  }

  /** What a verified proof was asked that it does not reach. */
  enum Query {
    /** A key. */
    KEY("the key"),
    /** A prefix. */
    PREFIX("the prefix"),
    /** A range. */
    RANGE("the range");

    private final String label;

    Query(String label) {
      this.label = label;
    }

    /**
     * Its name, for presentation.
     *
     * @return the label
     */
    public String label() {
      return label;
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
