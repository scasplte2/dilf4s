package xyz.kd5ujc.dilf4s.error;

import java.util.Optional;

/**
 * Malformed sigma input ({@code docs/specs/sigma.md} section 6), or a null argument ({@link TypeMismatch}). A
 * well-formed proof that fails is {@code false}, never one of these. Each case holds the schema's typed reason
 * ({@code shared/schemas/crypto-errors.cddl}).
 */
public sealed interface SigmaError
  permits
    SigmaError.InvalidProposition,
    SigmaError.InvalidPoint,
    SigmaError.ProofLength,
    SigmaError.ResponseOutOfRange,
    SigmaError.TypeMismatch {

  /**
   * The kind.
   *
   * @return the kind, whose {@link Kind#wire()} is the name the schema and the vectors give it
   */
  Kind kind();

  /**
   * {@code InvalidProposition}: a proposition that breaks section 3, other than by a point's encoding.
   *
   * @param reason which check
   */
  record InvalidProposition(PropositionReason reason) implements SigmaError {
    @Override
    public Kind kind() {
      return Kind.INVALID_PROPOSITION;
    }
  }

  /**
   * {@code InvalidPoint}: a statement point that is not the canonical encoding of a point of secp256k1.
   *
   * @param role which point of its leaf
   * @param reason which decoding check it fails
   */
  record InvalidPoint(PointRole role, GroupDecodeReason reason) implements SigmaError {
    @Override
    public Kind kind() {
      return Kind.INVALID_POINT;
    }
  }

  /**
   * {@code ProofLength}.
   *
   * @param expected the length the proposition fixes, in bytes
   * @param actual the proof's length, in bytes
   */
  record ProofLength(long expected, long actual) implements SigmaError {
    @Override
    public Kind kind() {
      return Kind.PROOF_LENGTH;
    }
  }

  /** {@code ResponseOutOfRange}. */
  record ResponseOutOfRange() implements SigmaError {
    @Override
    public Kind kind() {
      return Kind.RESPONSE_OUT_OF_RANGE;
    }
  }

  /**
   * {@code TypeMismatch}: a null argument, or a null element or component of one: the schema's {@code ArgumentType}
   * (its wire form is {@code canonical-error}'s {@code TypeMismatch} holding it, as each SDK refuses an argument not
   * of its host type).
   *
   * @param reason the argument's host type and position, and the null element's index
   */
  record TypeMismatch(SchemaReason.ArgumentType reason) implements SigmaError {
    @Override
    public Kind kind() {
      return Kind.TYPE_MISMATCH;
    }
  }

  /** A statement point of a sigma leaf (the schema's {@code sigma-point-role}). */
  enum PointRole {
    /** {@code dlog}'s public key. */
    PK("pk"),
    /** {@code dhtuple}'s {@code g}. */
    G("g"),
    /** {@code dhtuple}'s {@code h}. */
    H("h"),
    /** {@code dhtuple}'s {@code u}. */
    U("u"),
    /** {@code dhtuple}'s {@code v}. */
    V("v");

    private final String wire;

    PointRole(String wire) {
      this.wire = wire;
    }

    /**
     * The role as the schema writes it: for presentation and the wire, never to branch on.
     *
     * @return the wire text
     */
    public String wire() {
      return wire;
    }
  }

  /** A proposition's type (the schema's {@code sigma-proposition-type}). */
  enum PropositionType {
    /** {@code dlog}. */
    DLOG("dlog"),
    /** {@code dhtuple}. */
    DHTUPLE("dhtuple"),
    /** {@code and}. */
    AND("and"),
    /** {@code or}. */
    OR("or"),
    /** {@code threshold}. */
    THRESHOLD("threshold");

    private final String wire;

    PropositionType(String wire) {
      this.wire = wire;
    }

    /**
     * The type as the schema writes it: for presentation and the wire, never to branch on.
     *
     * @return the wire text
     */
    public String wire() {
      return wire;
    }
  }

  /** A canonical value's kind (the schema's {@code value-kind}). */
  enum ValueKind {
    /** {@code null}. */
    NULL("null"),
    /** {@code bool}. */
    BOOL("bool"),
    /** {@code int}. */
    INT("int"),
    /** {@code rational}. */
    RATIONAL("rational"),
    /** {@code text}. */
    TEXT("text"),
    /** {@code bytes}. */
    BYTES("bytes"),
    /** {@code array}. */
    ARRAY("array"),
    /** {@code map}. */
    MAP("map");

    private final String wire;

    ValueKind(String wire) {
      this.wire = wire;
    }

    /**
     * The kind as the schema writes it: for presentation and the wire, never to branch on.
     *
     * @return the wire text
     */
    public String wire() {
      return wire;
    }
  }

  /** Which check of section 3 a proposition fails (the schema's {@code sigma-proposition-reason}). */
  sealed interface PropositionReason
    permits
      PropositionReason.Identity,
      PropositionReason.Depth,
      PropositionReason.Leaves,
      PropositionReason.Threshold,
      PropositionReason.EmptyChildren,
      PropositionReason.Children,
      PropositionReason.Weight,
      PropositionReason.PointBytes,
      PropositionReason.ChildrenArray,
      PropositionReason.ThresholdInteger,
      PropositionReason.UnknownType,
      PropositionReason.ExpectedObject,
      PropositionReason.Fields {

    /**
     * A statement point is the identity.
     *
     * @param role which point
     */
    record Identity(PointRole role) implements PropositionReason {}

    /**
     * The proposition nests deeper than {@code max}.
     *
     * @param max the deepest allowed
     */
    record Depth(long max) implements PropositionReason {}

    /**
     * The proposition has more leaves than {@code max}.
     *
     * @param max the most allowed
     */
    record Leaves(long max) implements PropositionReason {}

    /**
     * A threshold's {@code k} outside {@code 1..children}.
     *
     * @param k the {@code k} given
     * @param children its number of children
     */
    record Threshold(long k, long children) implements PropositionReason {}

    /** A connective without children. */
    record EmptyChildren() implements PropositionReason {}

    /**
     * A connective with more children than {@code max}.
     *
     * @param max the most allowed
     */
    record Children(long max) implements PropositionReason {}

    /**
     * The canonical form weighs more than {@code max}.
     *
     * @param max the heaviest allowed
     */
    record Weight(long max) implements PropositionReason {}

    /**
     * A statement point's field is not bytes.
     *
     * @param role which point
     * @param actual the kind of value the field holds, if it holds one
     */
    record PointBytes(PointRole role, Optional<ValueKind> actual) implements PropositionReason {}

    /** A connective's children are not an array. */
    record ChildrenArray() implements PropositionReason {}

    /** A threshold's {@code k} is not an integer that fits 32 bits. */
    record ThresholdInteger() implements PropositionReason {}

    /** A node's type is not one of the five. */
    record UnknownType() implements PropositionReason {}

    /** A node is not a map. */
    record ExpectedObject() implements PropositionReason {}

    /**
     * A node does not have exactly its type's fields.
     *
     * @param proposition its type
     * @param count its number of fields, {@code type} included
     */
    record Fields(PropositionType proposition, long count) implements PropositionReason {}
  }

  /** Why 33 bytes are not the canonical encoding of a point of secp256k1 (the schema's {@code group-decode-reason}). */
  sealed interface GroupDecodeReason
    permits
      GroupDecodeReason.Width,
      GroupDecodeReason.InvalidPrefix,
      GroupDecodeReason.CoordinateRange,
      GroupDecodeReason.NotOnCurve,
      GroupDecodeReason.ForeignPoint,
      GroupDecodeReason.NonCanonicalEncoding {

    /**
     * Not 33 bytes.
     *
     * @param expected an element's width
     * @param actual the bytes' width
     */
    record Width(long expected, long actual) implements GroupDecodeReason {}

    /**
     * A prefix other than 02 or 03.
     *
     * @param actual the prefix byte
     */
    record InvalidPrefix(int actual) implements GroupDecodeReason {}

    /** {@code x} is not below the field modulus. */
    record CoordinateRange() implements GroupDecodeReason {}

    /**
     * {@code x} is not the x-coordinate of a point of secp256k1: the decoder refused to decompress it.
     *
     * @param cause the decoder's refusal, retained
     */
    record NotOnCurve(Throwable cause) implements GroupDecodeReason {}

    /**
     * An element built around the reference's constructor whose point is not one of secp256k1's; on the wire, {@code
     * NotOnCurve}. Bytes never decode to one.
     */
    record ForeignPoint() implements GroupDecodeReason {}

    /** The point decoded re-encodes to other bytes. */
    record NonCanonicalEncoding() implements GroupDecodeReason {}
  }

  /** The kinds of {@code SigmaError}, in the order the schema lists them. */
  enum Kind {
    /** {@code InvalidProposition}. */
    INVALID_PROPOSITION("InvalidProposition"),
    /** {@code InvalidPoint}. */
    INVALID_POINT("InvalidPoint"),
    /** {@code ProofLength}. */
    PROOF_LENGTH("ProofLength"),
    /** {@code ResponseOutOfRange}. */
    RESPONSE_OUT_OF_RANGE("ResponseOutOfRange"),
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
