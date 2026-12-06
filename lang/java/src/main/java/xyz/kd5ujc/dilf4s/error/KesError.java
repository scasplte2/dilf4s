package xyz.kd5ujc.dilf4s.error;

/**
 * A KES refusal ({@code docs/specs/kes.md} section 5), a leaf signer's refusal ({@link LeafRefused}), or a null argument
 * ({@link TypeMismatch}).
 */
public sealed interface KesError
  permits
    KesError.Malformed,
    KesError.PeriodOutOfRange,
    KesError.Exhausted,
    KesError.InconsistentKey,
    KesError.LeafRefused,
    KesError.TypeMismatch {

  /**
   * The kind.
   *
   * @return the kind, whose {@link Kind#wire()} is the name the schema and the vectors give it
   */
  Kind kind();

  /** {@code Malformed}: a parameter or input of the wrong shape, by its typed reason. */
  record Malformed(MalformedReason reason) implements KesError {
    @Override
    public Kind kind() {
      return Kind.MALFORMED;
    }

    /**
     * What the refused value is, for presentation.
     *
     * @return the refused value's name
     */
    public String what() {
      return reason.what();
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

  /**
   * {@code PeriodOutOfRange}: a period outside {@code [first, total)}.
   *
   * @param period the period asked for
   * @param first the first period allowed: 0, or a key's own period when it is evolved forward
   * @param total the construction's number of periods
   */
  record PeriodOutOfRange(long period, long first, long total) implements KesError {
    @Override
    public Kind kind() {
      return Kind.PERIOD_OUT_OF_RANGE;
    }
  }

  /** {@code Exhausted}. */
  record Exhausted(long period) implements KesError {
    @Override
    public Kind kind() {
      return Kind.EXHAUSTED;
    }
  }

  /** {@code InconsistentKey}: a signing key whose parts disagree, by how they do. */
  record InconsistentKey(Inconsistency reason) implements KesError {
    @Override
    public Kind kind() {
      return Kind.INCONSISTENT_KEY;
    }

    /**
     * The inconsistency, for presentation.
     *
     * @return the message
     */
    public String message() {
      return reason.message();
    }
  }

  /** An exact-width input of a KES operation. */
  enum Subject {
    /** A KES seed. */
    SEED("KES seed"),
    /** A KES signing key. */
    SIGNING_KEY("KES signing key"),
    /** A KES verifying key. */
    VERIFYING_KEY("KES verifying key"),
    /** A KES signature. */
    SIGNATURE("KES signature");

    private final String label;

    Subject(String label) {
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

  /** Why a KES parameter or input is malformed. */
  sealed interface MalformedReason
    permits MalformedReason.Width, MalformedReason.Depth, MalformedReason.Height, MalformedReason.Heights, MalformedReason.HashOutput {

    /**
     * What the refused value is, for presentation.
     *
     * @return the refused value's name
     */
    String what();

    /**
     * The refusal, for presentation.
     *
     * @return the message
     */
    String message();

    /** An input of the wrong width: {@code expected} and {@code actual} bytes. */
    record Width(Subject subject, long expected, long actual) implements MalformedReason {
      @Override
      public String what() {
        return subject.label();
      }

      @Override
      public String message() {
        return "expected " + expected + " bytes, got " + actual;
      }
    }

    /** A Cardano {@code SumKES} depth outside {@code [0, max]}. */
    record Depth(int actual, int max) implements MalformedReason {
      @Override
      public String what() {
        return "KES depth";
      }

      @Override
      public String message() {
        return "expected 0.." + max + ", got " + actual;
      }
    }

    /** A dilf4s sum tree height outside {@code [0, max]}. */
    record Height(int actual, int max) implements MalformedReason {
      @Override
      public String what() {
        return "KES height";
      }

      @Override
      public String message() {
        return "expected 0.." + max + ", got " + actual;
      }
    }

    /** A dilf4s product's heights: negative, or summing to more than {@code max}. */
    record Heights(int superHeight, int subHeight, int max) implements MalformedReason {
      @Override
      public String what() {
        return "KES heights";
      }

      @Override
      public String message() {
        return "expected non-negative heights summing to at most " + max + ", got (" + superHeight + ", " + subHeight + ")";
      }
    }

    /** A hash function whose digests are shorter than the construction needs. */
    record HashOutput(long outputSize, long minimum) implements MalformedReason {
      @Override
      public String what() {
        return "KES hash";
      }

      @Override
      public String message() {
        return "the hash has a " + outputSize + "-byte output; at least " + minimum + " required";
      }
    }
  }

  /** A sum tree whose active leaf is meant: a sum key's own, or a product key's super or sub tree. */
  enum TreeRole {
    /** A sum key's own tree. */
    SUM("active"),
    /** A product key's super tree. */
    SUPER("super"),
    /** A product key's sub tree. */
    SUB("sub");

    private final String label;

    TreeRole(String label) {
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

  /** How a signing key's parts disagree; {@code height} is that of the subtree where they do. */
  sealed interface Inconsistency
    permits
      Inconsistency.RightSeed,
      Inconsistency.RightSeedState,
      Inconsistency.ActiveSubtree,
      Inconsistency.LeafKey,
      Inconsistency.LeafNotErased,
      Inconsistency.ErasedLeaf,
      Inconsistency.UncertifiedSubtree {

    /**
     * The inconsistency, for presentation.
     *
     * @return the message
     */
    String message();

    /** The stored right seed does not regenerate the stored right subtree's key. */
    record RightSeed(int height) implements Inconsistency {
      @Override
      public String message() {
        return "the right seed at height " + height + " does not match its root";
      }
    }

    /** The right seed is erased exactly once the right half is in use, and at {@code period} it is not. */
    record RightSeedState(long period, int height) implements Inconsistency {
      @Override
      public String message() {
        return "right seed state does not match period " + period + " at height " + height;
      }
    }

    /** The active subtree's key is not the stored one. */
    record ActiveSubtree(int height) implements Inconsistency {
      @Override
      public String message() {
        return "active subtree root mismatch at height " + height;
      }
    }

    /** A leaf's seed does not give its stored verifying key. */
    record LeafKey() implements Inconsistency {
      @Override
      public String message() {
        return "leaf seed and verifying key disagree";
      }
    }

    /** A leaf that must be erased, in this tree, still holds a seed. */
    record LeafNotErased(TreeRole tree) implements Inconsistency {
      @Override
      public String message() {
        return "the " + tree.label() + " leaf holds a seed it must have erased";
      }
    }

    /** The leaf a signature needs is erased. */
    record ErasedLeaf(TreeRole tree) implements Inconsistency {
      @Override
      public String message() {
        return "the " + tree.label() + " leaf is erased";
      }
    }

    /** A product key's super signature does not certify its sub tree. */
    record UncertifiedSubtree() implements Inconsistency {
      @Override
      public String message() {
        return "the super signature does not certify the sub tree";
      }
    }
  }

  /**
   * A leaf's Ed25519 signer refused, in a call that signs with one (a signature; a product key's generation or
   * evolution, whose super leaf certifies each sub tree): its nonce was zero, so its signature would give the leaf key
   * away ({@link CryptoError.KeyReason.ZeroNonce}). The refusal is the signer's own, kept whole: its wire form is
   * {@code crypto-error}'s {@code InvalidKey}, as {@link TypeMismatch}'s is {@code canonical-error}'s. No input is known
   * to reach it.
   *
   * @param refusal the leaf signer's refusal
   */
  record LeafRefused(CryptoError.InvalidKey refusal) implements KesError {
    @Override
    public Kind kind() {
      return Kind.LEAF_REFUSED;
    }
  }

  /**
   * {@code TypeMismatch}: a null argument, or a null element or component of one: the schema's {@code ArgumentType}
   * (its wire form is {@code canonical-error}'s {@code TypeMismatch} holding it, as each SDK refuses an argument not
   * of its host type).
   *
   * @param reason the argument's host type and position, and the null element's index
   */
  record TypeMismatch(SchemaReason.ArgumentType reason) implements KesError {
    @Override
    public Kind kind() {
      return Kind.TYPE_MISMATCH;
    }
  }

  /** The kinds of {@code KesError}, in the order the schema lists them. */
  enum Kind {
    /** {@code Malformed}. */
    MALFORMED("Malformed"),
    /** {@code PeriodOutOfRange}. */
    PERIOD_OUT_OF_RANGE("PeriodOutOfRange"),
    /** {@code Exhausted}. */
    EXHAUSTED("Exhausted"),
    /** {@code InconsistentKey}. */
    INCONSISTENT_KEY("InconsistentKey"),
    /** {@code InvalidKey}: a leaf signer's refusal ({@link LeafRefused}), {@code crypto-error}'s kind. */
    LEAF_REFUSED("InvalidKey"),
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
