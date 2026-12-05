package xyz.kd5ujc.dilf4s.error;

/** A {@code .regexp} pattern of the profile ({@code profile-pattern}). */
public enum ProfilePattern {
  /** {@code ([0-9a-f]{2})*}: lowercase hex of whole bytes. */
  HEX("([0-9a-f]{2})*"),
  /** {@code 0x([0-9a-f]{2})*}: the same, {@code 0x}-prefixed. */
  HEX0X("0x([0-9a-f]{2})*"),
  /** {@code 0|[1-9][0-9]*}: a decimal without leading zeros. */
  DECIMAL("0|[1-9][0-9]*"),
  /** The versioned trie's state-key grammar. */
  STATE_KEY("[a-z0-9][a-z0-9._-]*(/[a-z0-9][a-z0-9._-]*)*");

  private final String wire;

  ProfilePattern(String wire) {
    this.wire = wire;
  }

  /**
   * The pattern as the schema writes it: for presentation and the wire, never to branch on.
   *
   * @return the pattern's text
   */
  public String wire() {
    return wire;
  }
}
