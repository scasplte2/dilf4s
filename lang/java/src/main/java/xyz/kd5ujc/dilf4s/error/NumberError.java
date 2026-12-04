package xyz.kd5ujc.dilf4s.error;

/**
 * Why a numerator and a denominator make no canonical number ({@code number-error} of
 * {@code shared/schemas/codec-errors.cddl}): a zero denominator, a part past the data model's bounds once in lowest
 * terms, or a null argument.
 */
public sealed interface NumberError
  permits NumberError.DivisionByZero, NumberError.RationalTooWide, NumberError.IntegerTooWide, NumberError.TypeMismatch {

  /**
   * The kind.
   *
   * @return the kind, whose {@link Kind#wire()} is the name the schema gives it
   */
  Kind kind();

  /** {@code DivisionByZero}: a zero denominator. */
  record DivisionByZero() implements NumberError {
    @Override
    public Kind kind() {
      return Kind.DIVISION_BY_ZERO;
    }
  }

  /**
   * {@code RationalTooWide}: a rational, in lowest terms, whose numerator or denominator is wider than the data model
   * allows.
   *
   * @param limit the bound, in bits ({@code MaxRationalBits})
   */
  record RationalTooWide(long limit) implements NumberError {
    @Override
    public Kind kind() {
      return Kind.RATIONAL_TOO_WIDE;
    }
  }

  /**
   * {@code IntegerTooWide}: a number that reduces to an integer wider than the data model allows.
   *
   * @param limit the bound, in bits ({@code MaxIntegerBits})
   */
  record IntegerTooWide(long limit) implements NumberError {
    @Override
    public Kind kind() {
      return Kind.INTEGER_TOO_WIDE;
    }
  }

  /**
   * {@code TypeMismatch}: a null argument.
   *
   * @param reason which argument was null ({@link SchemaReason.ArgumentType})
   */
  record TypeMismatch(SchemaReason reason) implements NumberError {
    @Override
    public Kind kind() {
      return Kind.TYPE_MISMATCH;
    }
  }

  /** The kinds of {@code NumberError}, in the order the schema lists them. */
  enum Kind {
    /** {@code DivisionByZero}. */
    DIVISION_BY_ZERO("DivisionByZero"),
    /** {@code RationalTooWide}. */
    RATIONAL_TOO_WIDE("RationalTooWide"),
    /** {@code IntegerTooWide}. */
    INTEGER_TOO_WIDE("IntegerTooWide"),
    /** {@code TypeMismatch}. */
    TYPE_MISMATCH("TypeMismatch");

    private final String wire;

    Kind(String wire) {
      this.wire = wire;
    }

    /**
     * The kind's name as the schema writes it: for presentation and the wire, never to branch on.
     *
     * @return the wire name
     */
    public String wire() {
      return wire;
    }
  }
}
