package xyz.kd5ujc.dilf4s.error;

/** A CBOR item outside the data model. */
public sealed interface UnsupportedItem
  permits
    UnsupportedItem.FloatOrSimple,
    UnsupportedItem.SimpleValue,
    UnsupportedItem.IndefiniteLength,
    UnsupportedItem.ReservedInfo,
    UnsupportedItem.Tag,
    UnsupportedItem.NonTextKey {

  /**
   * The kind.
   *
   * @return the kind, whose {@link Kind#wire()} is the name the schema and the vectors give it
   */
  Kind kind();

  /** {@code FloatOrSimple}. */
  record FloatOrSimple(int info) implements UnsupportedItem {
    @Override
    public Kind kind() {
      return Kind.FLOAT_OR_SIMPLE;
    }
  }

  /** {@code SimpleValue}. */
  record SimpleValue(int value) implements UnsupportedItem {
    @Override
    public Kind kind() {
      return Kind.SIMPLE_VALUE;
    }
  }

  /** {@code IndefiniteLength}. */
  record IndefiniteLength() implements UnsupportedItem {
    @Override
    public Kind kind() {
      return Kind.INDEFINITE_LENGTH;
    }
  }

  /** {@code ReservedInfo}. */
  record ReservedInfo(int info) implements UnsupportedItem {
    @Override
    public Kind kind() {
      return Kind.RESERVED_INFO;
    }
  }

  /** {@code Tag}. */
  record Tag(java.math.BigInteger tag) implements UnsupportedItem {
    @Override
    public Kind kind() {
      return Kind.TAG;
    }
  }

  /** {@code NonTextKey}. */
  record NonTextKey() implements UnsupportedItem {
    @Override
    public Kind kind() {
      return Kind.NON_TEXT_KEY;
    }
  }

  /** The kinds of {@code UnsupportedItem}, in the order the schema lists them. */
  enum Kind {
    /** {@code FloatOrSimple}. */
    FLOAT_OR_SIMPLE("FloatOrSimple"),
    /** {@code SimpleValue}. */
    SIMPLE_VALUE("SimpleValue"),
    /** {@code IndefiniteLength}. */
    INDEFINITE_LENGTH("IndefiniteLength"),
    /** {@code ReservedInfo}. */
    RESERVED_INFO("ReservedInfo"),
    /** {@code Tag}. */
    TAG("Tag"),
    /** {@code NonTextKey}. */
    NON_TEXT_KEY("NonTextKey");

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
