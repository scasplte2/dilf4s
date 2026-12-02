package xyz.kd5ujc.dilf4s.error;

/** A JSON number bound that a number exceeds. */
public sealed interface NumberBound
  permits
    NumberBound.Digits,
    NumberBound.Scale,
    NumberBound.Exponents {

  /**
   * The kind.
   *
   * @return the kind, whose {@link Kind#wire()} is the name the schema and the vectors give it
   */
  Kind kind();

  /** {@code Digits}. */
  record Digits(long digits, long limit) implements NumberBound {
    @Override
    public Kind kind() {
      return Kind.DIGITS;
    }
  }

  /** {@code Scale}. */
  record Scale(int scale, long limit) implements NumberBound {
    @Override
    public Kind kind() {
      return Kind.SCALE;
    }
  }

  /** {@code Exponents}: the text's exponents, summed up to and including this number's, past the budget. */
  record Exponents(long exponents, long limit) implements NumberBound {
    @Override
    public Kind kind() {
      return Kind.EXPONENTS;
    }
  }

  /** The kinds of {@code NumberBound}, in the order the schema lists them. */
  enum Kind {
    /** {@code Digits}. */
    DIGITS("Digits"),
    /** {@code Scale}. */
    SCALE("Scale"),
    /** {@code Exponents}. */
    EXPONENTS("Exponents");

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
