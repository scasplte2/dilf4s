package xyz.kd5ujc.dilf4s.error;

/**
 * A BN254 operation's refusal ({@code docs/specs/zk.md} section 1), or a null argument ({@link TypeMismatch}). Each case
 * holds the schema's typed reason ({@code shared/schemas/crypto-errors.cddl}); the native engine's own failure is
 * retained as its cause.
 */
public sealed interface ZkError
  permits
    ZkError.Malformed,
    ZkError.InvalidPoint,
    ZkError.TypeMismatch {

  /**
   * The kind.
   *
   * @return the kind, whose {@link Kind#wire()} is the name the schema and the vectors give it
   */
  Kind kind();

  /**
   * {@code Malformed}: a wrong width or a coordinate not below p.
   *
   * @param reason which
   */
  record Malformed(MalformedReason reason) implements ZkError {
    @Override
    public Kind kind() {
      return Kind.MALFORMED;
    }
  }

  /**
   * {@code InvalidPoint}: a point off the curve or twist, or a G2 point outside the order-r subgroup.
   *
   * @param reason which
   */
  record InvalidPoint(PointReason reason) implements ZkError {
    @Override
    public Kind kind() {
      return Kind.INVALID_POINT;
    }
  }

  /**
   * {@code TypeMismatch}: a null argument, or a null element or component of one: the schema's {@code ArgumentType}
   * (its wire form is {@code canonical-error}'s {@code TypeMismatch} holding it, as each SDK refuses an argument not
   * of its host type).
   *
   * @param reason the argument's host type and position, and the null element's index
   */
  record TypeMismatch(SchemaReason.ArgumentType reason) implements ZkError {
    @Override
    public Kind kind() {
      return Kind.TYPE_MISMATCH;
    }
  }

  /** An exact-width encoding an operation reads (the schema's {@code zk-encoding}). */
  enum Encoding {
    /** A G1 point, 64 bytes. */
    G1_POINT("g1Point"),
    /** A G2 point, 128 bytes. */
    G2_POINT("g2Point"),
    /** A scalar, 32 bytes. */
    SCALAR("scalar");

    private final String wire;

    Encoding(String wire) {
      this.wire = wire;
    }

    /**
     * The encoding as the schema writes it: for presentation and the wire, never to branch on.
     *
     * @return the wire text
     */
    public String wire() {
      return wire;
    }
  }

  /** A base-field coordinate (the schema's {@code zk-coordinate}). */
  enum Coordinate {
    /** G1's x. */
    G1_X("g1X"),
    /** G1's y. */
    G1_Y("g1Y"),
    /** G2's x, imaginary part. */
    G2_X_IMAG("g2XImag"),
    /** G2's x, real part. */
    G2_X_REAL("g2XReal"),
    /** G2's y, imaginary part. */
    G2_Y_IMAG("g2YImag"),
    /** G2's y, real part. */
    G2_Y_REAL("g2YReal"),
    /** An Fp2 element's real part. */
    FP2_REAL("fp2Real"),
    /** An Fp2 element's imaginary part. */
    FP2_IMAG("fp2Imag");

    private final String wire;

    Coordinate(String wire) {
      this.wire = wire;
    }

    /**
     * The coordinate as the schema writes it: for presentation and the wire, never to branch on.
     *
     * @return the wire text
     */
    public String wire() {
      return wire;
    }
  }

  /** A BN254 group (the schema's {@code zk-group}). */
  enum Group {
    /** G1. */
    G1("g1"),
    /** G2. */
    G2("g2");

    private final String wire;

    Group(String wire) {
      this.wire = wire;
    }

    /**
     * The group as the schema writes it: for presentation and the wire, never to branch on.
     *
     * @return the wire text
     */
    public String wire() {
      return wire;
    }
  }

  /** A BN254 operation (the schema's {@code zk-operation}). */
  enum Operation {
    /** EIP-196's addition. */
    ADD("add"),
    /** EIP-196's multiplication. */
    MUL("mul"),
    /** EIP-197's pairing. */
    PAIRING("pairing");

    private final String wire;

    Operation(String wire) {
      this.wire = wire;
    }

    /**
     * The operation as the schema writes it: for presentation and the wire, never to branch on.
     *
     * @return the wire text
     */
    public String wire() {
      return wire;
    }
  }

  /** Why a BN254 input is malformed (the schema's {@code zk-malformed-reason}). */
  sealed interface MalformedReason
    permits
      MalformedReason.Width,
      MalformedReason.PairingInputWidth,
      MalformedReason.NonCanonical,
      MalformedReason.Backend,
      MalformedReason.BackendFailure {

    /**
     * An encoding of the wrong width.
     *
     * @param encoding which encoding
     * @param expected its width, in bytes
     * @param actual the input's width, in bytes
     */
    record Width(Encoding encoding, long expected, long actual) implements MalformedReason {}

    /**
     * Pairing input that is not whole 192-byte pairs.
     *
     * @param actual the input's width, in bytes
     */
    record PairingInputWidth(long actual) implements MalformedReason {}

    /**
     * A coordinate not below p.
     *
     * @param coordinate which coordinate
     */
    record NonCanonical(Coordinate coordinate) implements MalformedReason {}

    /**
     * The gnark engine's status other than success, which names no coordinate.
     *
     * @param operation the operation
     * @param status the library's status
     * @param inputWidth the input's width, in bytes
     */
    record Backend(Operation operation, int status, long inputWidth) implements MalformedReason {}

    /**
     * The gnark engine's native call failed.
     *
     * @param operation the operation
     * @param inputWidth the input's width, in bytes
     * @param cause the failure, retained
     */
    record BackendFailure(Operation operation, long inputWidth, Throwable cause) implements MalformedReason {}
  }

  /** Why a BN254 point is invalid (the schema's {@code zk-point-reason}). */
  sealed interface PointReason permits PointReason.NotOnCurve, PointReason.NotInSubgroup, PointReason.Backend {

    /**
     * A point off its curve (G1) or twist (G2).
     *
     * @param group its group
     */
    record NotOnCurve(Group group) implements PointReason {}

    /** A G2 point on the twist outside the order-r subgroup. */
    record NotInSubgroup() implements PointReason {}

    /**
     * The gnark engine's point status, which places no point.
     *
     * @param operation the operation
     * @param status the library's status
     * @param inputWidth the input's width, in bytes
     */
    record Backend(Operation operation, int status, long inputWidth) implements PointReason {}
  }

  /** The kinds of {@code ZkError}, in the order the schema lists them. */
  enum Kind {
    /** {@code Malformed}. */
    MALFORMED("Malformed"),
    /** {@code InvalidPoint}. */
    INVALID_POINT("InvalidPoint"),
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
