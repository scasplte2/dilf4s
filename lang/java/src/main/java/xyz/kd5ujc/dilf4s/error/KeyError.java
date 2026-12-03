package xyz.kd5ujc.dilf4s.error;

/** A key derivation the reference refuses, or a null argument ({@link TypeMismatch}). */
public sealed interface KeyError
  permits
    KeyError.InvalidEntropy,
    KeyError.InvalidMnemonic,
    KeyError.InvalidWordList,
    KeyError.InvalidPassphrase,
    KeyError.InvalidDerivation,
    KeyError.InvalidPath,
    KeyError.TypeMismatch {

  /**
   * The kind.
   *
   * @return the kind, whose {@link Kind#wire()} is the name the schema and the vectors give it
   */
  Kind kind();

  /** {@code InvalidEntropy}. */
  record InvalidEntropy(String reason) implements KeyError {
    @Override
    public Kind kind() {
      return Kind.INVALID_ENTROPY;
    }
  }

  /** {@code InvalidMnemonic}. */
  record InvalidMnemonic(String reason) implements KeyError {
    @Override
    public Kind kind() {
      return Kind.INVALID_MNEMONIC;
    }
  }

  /** {@code InvalidWordList}. */
  record InvalidWordList(String reason, java.util.Optional<Preview> separator) implements KeyError {
    @Override
    public Kind kind() {
      return Kind.INVALID_WORD_LIST;
    }
  }

  /** {@code InvalidPassphrase}: a passphrase holding a code point Unicode 15.0 does not assign. */
  record InvalidPassphrase(String reason) implements KeyError {
    @Override
    public Kind kind() {
      return Kind.INVALID_PASSPHRASE;
    }
  }

  /** {@code InvalidDerivation}. */
  record InvalidDerivation(String reason) implements KeyError {
    @Override
    public Kind kind() {
      return Kind.INVALID_DERIVATION;
    }
  }

  /** {@code InvalidPath}. */
  record InvalidPath(PathRefusal refusal, String reason) implements KeyError {
    @Override
    public Kind kind() {
      return Kind.INVALID_PATH;
    }
  }

  /**
   * {@code TypeMismatch}: a null argument.
   *
   * @param argument the argument that was null
   */
  record TypeMismatch(Argument argument) implements KeyError {
    @Override
    public Kind kind() {
      return Kind.TYPE_MISMATCH;
    }
  }

  /** The kinds of {@code KeyError}, in the order the schema lists them. */
  enum Kind {
    /** {@code InvalidEntropy}. */
    INVALID_ENTROPY("InvalidEntropy"),
    /** {@code InvalidMnemonic}. */
    INVALID_MNEMONIC("InvalidMnemonic"),
    /** {@code InvalidWordList}. */
    INVALID_WORD_LIST("InvalidWordList"),
    /** {@code InvalidPassphrase}. */
    INVALID_PASSPHRASE("InvalidPassphrase"),
    /** {@code InvalidDerivation}. */
    INVALID_DERIVATION("InvalidDerivation"),
    /** {@code InvalidPath}. */
    INVALID_PATH("InvalidPath"),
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
