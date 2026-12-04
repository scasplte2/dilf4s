package xyz.kd5ujc.dilf4s.error;

import xyz.kd5ujc.dilf4s.Hashing;

/** A hash refusal ({@code shared/schemas/hash-errors.cddl}), or a null argument ({@link TypeMismatch}). */
public sealed interface HashError
  permits
    HashError.InvalidLength,
    HashError.InvalidHex,
    HashError.InvalidDomainTag,
    HashError.InvalidExpansion,
    HashError.UnknownAlgorithm,
    HashError.TypeMismatch {

  /**
   * The kind.
   *
   * @return the kind, whose {@link Kind#wire()} is the name the schema and the vectors give it
   */
  Kind kind();

  /** {@code InvalidLength}. */
  record InvalidLength(Hashing.Algorithm algorithm, long expected, long actual) implements HashError {
    @Override
    public Kind kind() {
      return Kind.INVALID_LENGTH;
    }
  }

  /** {@code InvalidHex}. */
  record InvalidHex(long offset) implements HashError {
    @Override
    public Kind kind() {
      return Kind.INVALID_HEX;
    }
  }

  /** {@code InvalidDomainTag}. */
  record InvalidDomainTag(Preview tag) implements HashError {
    @Override
    public Kind kind() {
      return Kind.INVALID_DOMAIN_TAG;
    }
  }

  /** {@code InvalidExpansion}. */
  record InvalidExpansion(ExpansionRefusal refusal, Hashing.Algorithm algorithm, long limit) implements HashError {
    @Override
    public Kind kind() {
      return Kind.INVALID_EXPANSION;
    }
  }

  /** {@code UnknownAlgorithm}. */
  record UnknownAlgorithm(Preview name) implements HashError {
    @Override
    public Kind kind() {
      return Kind.UNKNOWN_ALGORITHM;
    }
  }

  /**
   * {@code TypeMismatch}: a null argument, or a null element or component of one: the schema's {@code ArgumentType}
   * (its wire form is {@code canonical-error}'s {@code TypeMismatch} holding it, as each SDK refuses an argument not
   * of its host type).
   *
   * @param reason the argument's host type and position, and the null element's index
   */
  record TypeMismatch(SchemaReason.ArgumentType reason) implements HashError {
    @Override
    public Kind kind() {
      return Kind.TYPE_MISMATCH;
    }
  }

  /** The kinds of {@code HashError}, in the order the schema lists them. */
  enum Kind {
    /** {@code InvalidLength}. */
    INVALID_LENGTH("InvalidLength"),
    /** {@code InvalidHex}. */
    INVALID_HEX("InvalidHex"),
    /** {@code InvalidDomainTag}. */
    INVALID_DOMAIN_TAG("InvalidDomainTag"),
    /** {@code InvalidExpansion}. */
    INVALID_EXPANSION("InvalidExpansion"),
    /** {@code UnknownAlgorithm}. */
    UNKNOWN_ALGORITHM("UnknownAlgorithm"),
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
