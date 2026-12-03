package xyz.kd5ujc.dilf4s.error;

/**
 * Why the native backends did not load ({@code Backends.load}): which backend, and what it raised, kept whole as the
 * cause (never rendered to text here; {@link #message()} renders it for presentation).
 */
public sealed interface LoadError permits LoadError.Failed, LoadError.Unlinked {

  /**
   * The kind.
   *
   * @return the kind, whose {@link Kind#wire()} is its name
   */
  Kind kind();

  /**
   * The backend that failed.
   *
   * @return the backend
   */
  Backend backend();

  /**
   * What the load raised.
   *
   * @return the throwable, as it was raised
   */
  Throwable cause();

  /**
   * The failure, for presentation only: the backend, then the cause's class and message (or its class alone, when it has
   * none). Never parse it.
   *
   * @return the message
   */
  default String message() {
    final String detail = cause().getMessage();
    return backend() + ": " + cause().getClass().getName() + (detail == null ? "" : ": " + detail);
  }

  /** The native backends, in the order they are loaded. */
  enum Backend {
    /** libsecp256k1, through ACINQ's JNI bindings. */
    SECP256K1,
    /** blst, through Teku's jblst, and its self-check. */
    BLS12_381,
    /** The JLVM evaluator, which loads its own secp256k1, BLS12-381 and gnark (BN254) backends. */
    JLVM
  }

  /**
   * The load raised a non-fatal failure (an unsupported platform, the BLS self-check).
   *
   * @param backend the backend
   * @param cause what the load raised
   */
  record Failed(Backend backend, Throwable cause) implements LoadError {
    @Override
    public Kind kind() {
      return Kind.FAILED;
    }
  }

  /**
   * The native library did not link: a {@code LinkageError} ({@code UnsatisfiedLinkError}, {@code
   * ExceptionInInitializerError}, ...), which the effect runtime treats as fatal.
   *
   * @param backend the backend
   * @param cause the linkage error
   */
  record Unlinked(Backend backend, LinkageError cause) implements LoadError {
    @Override
    public Kind kind() {
      return Kind.UNLINKED;
    }
  }

  /** The kinds of {@code LoadError}. */
  enum Kind {
    /** {@code Failed}. */
    FAILED("Failed"),
    /** {@code Unlinked}. */
    UNLINKED("Unlinked");

    private final String wire;

    Kind(String wire) {
      this.wire = wire;
    }

    /**
     * The kind's name: for presentation, never to branch on.
     *
     * @return the name
     */
    public String wire() {
      return wire;
    }
  }
}
