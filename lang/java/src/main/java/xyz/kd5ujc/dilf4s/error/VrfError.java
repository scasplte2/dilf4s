package xyz.kd5ujc.dilf4s.error;

/** A VRF refusal ({@code docs/specs/vrf.md} section 3), or a null argument ({@link TypeMismatch}). */
public sealed interface VrfError
  permits
    VrfError.Malformed,
    VrfError.InvalidPublicKey,
    VrfError.SmallOrderPublicKey,
    VrfError.InvalidGamma,
    VrfError.NonCanonicalScalar,
    VrfError.ChallengeMismatch,
    VrfError.KeyMismatch,
    VrfError.HashToCurveFailed,
    VrfError.TypeMismatch {

  /**
   * The kind.
   *
   * @return the kind, whose {@link Kind#wire()} is the name the schema and the vectors give it
   */
  Kind kind();

  /** {@code Malformed}. */
  record Malformed(String what, String reason) implements VrfError {
    @Override
    public Kind kind() {
      return Kind.MALFORMED;
    }
  }

  /** {@code InvalidPublicKey}. */
  record InvalidPublicKey() implements VrfError {
    @Override
    public Kind kind() {
      return Kind.INVALID_PUBLIC_KEY;
    }
  }

  /** {@code SmallOrderPublicKey}. */
  record SmallOrderPublicKey() implements VrfError {
    @Override
    public Kind kind() {
      return Kind.SMALL_ORDER_PUBLIC_KEY;
    }
  }

  /** {@code InvalidGamma}. */
  record InvalidGamma() implements VrfError {
    @Override
    public Kind kind() {
      return Kind.INVALID_GAMMA;
    }
  }

  /** {@code NonCanonicalScalar}. */
  record NonCanonicalScalar() implements VrfError {
    @Override
    public Kind kind() {
      return Kind.NON_CANONICAL_SCALAR;
    }
  }

  /** {@code ChallengeMismatch}. */
  record ChallengeMismatch() implements VrfError {
    @Override
    public Kind kind() {
      return Kind.CHALLENGE_MISMATCH;
    }
  }

  /** {@code KeyMismatch}. */
  record KeyMismatch() implements VrfError {
    @Override
    public Kind kind() {
      return Kind.KEY_MISMATCH;
    }
  }

  /** {@code HashToCurveFailed}. */
  record HashToCurveFailed(String reason) implements VrfError {
    @Override
    public Kind kind() {
      return Kind.HASH_TO_CURVE_FAILED;
    }
  }

  /**
   * {@code TypeMismatch}: a null argument.
   *
   * @param argument the argument that was null
   */
  record TypeMismatch(Argument argument) implements VrfError {
    @Override
    public Kind kind() {
      return Kind.TYPE_MISMATCH;
    }
  }

  /** The kinds of {@code VrfError}, in the order the schema lists them. */
  enum Kind {
    /** {@code Malformed}. */
    MALFORMED("Malformed"),
    /** {@code InvalidPublicKey}. */
    INVALID_PUBLIC_KEY("InvalidPublicKey"),
    /** {@code SmallOrderPublicKey}. */
    SMALL_ORDER_PUBLIC_KEY("SmallOrderPublicKey"),
    /** {@code InvalidGamma}. */
    INVALID_GAMMA("InvalidGamma"),
    /** {@code NonCanonicalScalar}. */
    NON_CANONICAL_SCALAR("NonCanonicalScalar"),
    /** {@code ChallengeMismatch}. */
    CHALLENGE_MISMATCH("ChallengeMismatch"),
    /** {@code KeyMismatch}. */
    KEY_MISMATCH("KeyMismatch"),
    /** {@code HashToCurveFailed}. */
    HASH_TO_CURVE_FAILED("HashToCurveFailed"),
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
