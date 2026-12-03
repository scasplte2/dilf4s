package xyz.kd5ujc.dilf4s.error;

/** Every way a JLVM parse or evaluation fails ({@code docs/specs/jlvm.md} section 3), or a null argument ({@link TypeMismatch}). The kind, an operation-level kind's {@code op} (the operation's wire name, or {@code var}) and a {@code Crypto} error's cause are normative; messages are not. */
public sealed interface JlvmError
  permits
    JlvmError.Malformed,
    JlvmError.Type,
    JlvmError.Arity,
    JlvmError.Arithmetic,
    JlvmError.Domain,
    JlvmError.Crypto,
    JlvmError.Limit,
    JlvmError.OutOfGas,
    JlvmError.TypeMismatch {

  /**
   * The kind.
   *
   * @return the kind, whose {@link Kind#wire()} is the name the schema and the vectors give it
   */
  Kind kind();

  /** {@code Malformed}. */
  record Malformed(String message) implements JlvmError {
    @Override
    public Kind kind() {
      return Kind.MALFORMED;
    }
  }

  /** {@code Type}. */
  record Type(String op, String message) implements JlvmError {
    @Override
    public Kind kind() {
      return Kind.TYPE;
    }
  }

  /** {@code Arity}. */
  record Arity(String op, String message) implements JlvmError {
    @Override
    public Kind kind() {
      return Kind.ARITY;
    }
  }

  /** {@code Arithmetic}. */
  record Arithmetic(String op, String message) implements JlvmError {
    @Override
    public Kind kind() {
      return Kind.ARITHMETIC;
    }
  }

  /** {@code Domain}. */
  record Domain(String op, String message) implements JlvmError {
    @Override
    public Kind kind() {
      return Kind.DOMAIN;
    }
  }

  /** {@code Crypto}. */
  record Crypto(String op, String message, java.util.Optional<CryptoCause> cause) implements JlvmError {
    @Override
    public Kind kind() {
      return Kind.CRYPTO;
    }
  }

  /** {@code Limit}. */
  record Limit(String message) implements JlvmError {
    @Override
    public Kind kind() {
      return Kind.LIMIT;
    }
  }

  /** {@code OutOfGas}. */
  record OutOfGas(long required, long available) implements JlvmError {
    @Override
    public Kind kind() {
      return Kind.OUT_OF_GAS;
    }
  }

  /**
   * {@code TypeMismatch}: a null argument.
   *
   * @param argument the argument that was null
   */
  record TypeMismatch(Argument argument) implements JlvmError {
    @Override
    public Kind kind() {
      return Kind.TYPE_MISMATCH;
    }
  }

  /** The kinds of {@code JlvmError}, in the order the schema lists them. */
  enum Kind {
    /** {@code Malformed}. */
    MALFORMED("Malformed"),
    /** {@code Type}. */
    TYPE("Type"),
    /** {@code Arity}. */
    ARITY("Arity"),
    /** {@code Arithmetic}. */
    ARITHMETIC("Arithmetic"),
    /** {@code Domain}. */
    DOMAIN("Domain"),
    /** {@code Crypto}. */
    CRYPTO("Crypto"),
    /** {@code Limit}. */
    LIMIT("Limit"),
    /** {@code OutOfGas}. */
    OUT_OF_GAS("OutOfGas"),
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
