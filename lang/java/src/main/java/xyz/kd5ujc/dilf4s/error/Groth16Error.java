package xyz.kd5ujc.dilf4s.error;

/**
 * A Groth16 refusal ({@code docs/specs/zk.md} section 2), or a null argument ({@link TypeMismatch}). Each case holds the
 * schema's typed reason ({@code shared/schemas/crypto-errors.cddl}); a BN254 refusal met inside the check is retained
 * as its {@link ZkError} reason.
 */
public sealed interface Groth16Error
  permits
    Groth16Error.Malformed,
    Groth16Error.InvalidProof,
    Groth16Error.PairingCheckFailed,
    Groth16Error.Rejected,
    Groth16Error.TypeMismatch {

  /**
   * The kind.
   *
   * @return the kind, whose {@link Kind#wire()} is the name the schema and the vectors give it
   */
  Kind kind();

  /**
   * {@code Malformed}: a wrong shape.
   *
   * @param reason which
   */
  record Malformed(MalformedReason reason) implements Groth16Error {
    @Override
    public Kind kind() {
      return Kind.MALFORMED;
    }
  }

  /**
   * {@code InvalidProof}: well-formed but invalid.
   *
   * @param reason which
   */
  record InvalidProof(InvalidReason reason) implements Groth16Error {
    @Override
    public Kind kind() {
      return Kind.INVALID_PROOF;
    }
  }

  /** {@code PairingCheckFailed}. */
  record PairingCheckFailed() implements Groth16Error {
    @Override
    public Kind kind() {
      return Kind.PAIRING_CHECK_FAILED;
    }
  }

  /**
   * {@code Rejected}: a wrapper's framing, checked before the proof.
   *
   * @param framing which part of SP1's framing
   */
  record Rejected(Framing framing) implements Groth16Error {
    @Override
    public Kind kind() {
      return Kind.REJECTED;
    }
  }

  /**
   * {@code TypeMismatch}: a null argument, or a null element or component of one: the schema's {@code ArgumentType}
   * (its wire form is {@code canonical-error}'s {@code TypeMismatch} holding it, as each SDK refuses an argument not
   * of its host type).
   *
   * @param reason the argument's host type and position, and the null element's index
   */
  record TypeMismatch(SchemaReason.ArgumentType reason) implements Groth16Error {
    @Override
    public Kind kind() {
      return Kind.TYPE_MISMATCH;
    }
  }

  /** An exact-width input of a Groth16 check that the binding reads (the schema's {@code groth16-subject}). */
  enum Subject {
    /** The 256-byte proof. */
    PROOF("proof"),
    /** SP1's program key. */
    PROGRAM_VKEY("programVKey"),
    /** SP1's framed proof bytes. */
    PROOF_BYTES("proofBytes");

    private final String wire;

    Subject(String wire) {
      this.wire = wire;
    }

    /**
     * The subject as the schema writes it: for presentation and the wire, never to branch on.
     *
     * @return the wire text
     */
    public String wire() {
      return wire;
    }
  }

  /** A proof's point (the schema's {@code groth16-proof-point}). */
  enum ProofPoint {
    /** {@code A}. */
    A("a"),
    /** {@code B}. */
    B("b"),
    /** {@code C}. */
    C("c");

    private final String wire;

    ProofPoint(String wire) {
      this.wire = wire;
    }

    /**
     * The point as the schema writes it: for presentation and the wire, never to branch on.
     *
     * @return the wire text
     */
    public String wire() {
      return wire;
    }
  }

  /** A coordinate of {@code A}, read to negate it (the schema's {@code groth16-coordinate}). */
  enum Coordinate {
    /** {@code A.x}. */
    A_X("aX"),
    /** {@code A.y}. */
    A_Y("aY");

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

  /** SP1's framing of a proof (the schema's {@code groth16-framing}). */
  enum Framing {
    /** The verifier selector. */
    SELECTOR("selector"),
    /** The exit code, which must be zero. */
    EXIT_CODE("exitCode"),
    /** The VK root. */
    VK_ROOT("vkRoot");

    private final String wire;

    Framing(String wire) {
      this.wire = wire;
    }

    /**
     * The part as the schema writes it: for presentation and the wire, never to branch on.
     *
     * @return the wire text
     */
    public String wire() {
      return wire;
    }
  }

  /** Why a Groth16 input is malformed (the schema's {@code groth16-malformed-reason}). */
  sealed interface MalformedReason
    permits
      MalformedReason.Width,
      MalformedReason.EmptyIc,
      MalformedReason.NonCanonical,
      MalformedReason.InputCount,
      MalformedReason.Curve {

    /**
     * An input of the wrong width.
     *
     * @param subject which input
     * @param expected its width, in bytes
     * @param actual the input's width, in bytes
     */
    record Width(Subject subject, long expected, long actual) implements MalformedReason {}

    /** A verifying key without the constant IC point. */
    record EmptyIc() implements MalformedReason {}

    /**
     * A coordinate of {@code A} not below p.
     *
     * @param coordinate which
     */
    record NonCanonical(Coordinate coordinate) implements MalformedReason {}

    /**
     * Not the key's number of public inputs.
     *
     * @param expected the key's number
     * @param actual the number given
     */
    record InputCount(long expected, long actual) implements MalformedReason {}

    /**
     * A malformed BN254 encoding met decoding a point.
     *
     * @param reason its refusal
     */
    record Curve(ZkError.MalformedReason reason) implements MalformedReason {}
  }

  /** Why a well-formed Groth16 proof is invalid (the schema's {@code groth16-invalid-reason}). */
  sealed interface InvalidReason permits InvalidReason.Identity, InvalidReason.InputNotInField, InvalidReason.Curve {

    /**
     * A proof's point is the identity.
     *
     * @param point which
     */
    record Identity(ProofPoint point) implements InvalidReason {}

    /**
     * A public input not below r: the first.
     *
     * @param index its position, from 0
     */
    record InputNotInField(long index) implements InvalidReason {}

    /**
     * An invalid BN254 point met decoding a point.
     *
     * @param reason its refusal
     */
    record Curve(ZkError.PointReason reason) implements InvalidReason {}
  }

  /** The kinds of {@code Groth16Error}, in the order the schema lists them. */
  enum Kind {
    /** {@code Malformed}. */
    MALFORMED("Malformed"),
    /** {@code InvalidProof}. */
    INVALID_PROOF("InvalidProof"),
    /** {@code PairingCheckFailed}. */
    PAIRING_CHECK_FAILED("PairingCheckFailed"),
    /** {@code Rejected}. */
    REJECTED("Rejected"),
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
