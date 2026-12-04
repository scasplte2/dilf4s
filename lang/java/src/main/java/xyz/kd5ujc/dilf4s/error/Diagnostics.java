package xyz.kd5ujc.dilf4s.error;

import java.util.stream.Collectors;

/** The reference's presentation of a preview and a range's end, for the families' {@code message()} only. */
final class Diagnostics {
  private Diagnostics() {}

  /**
   * A preview as a path segment shows it: its head with JSON's escapes, then an ellipsis when truncated.
   *
   * @param p the preview
   * @return the rendering
   */
  static String brief(Preview p) {
    return escape(p.head()) + (p.truncated() ? "…" : "");
  }

  /**
   * A preview quoted, an ellipsis when truncated, and its length: {@code "abc" (UTF-8 length 3)}.
   *
   * @param p the preview
   * @return the rendering
   */
  static String quoted(Preview p) {
    return "\"" + escape(p.head()) + "\"" + (p.truncated() ? "…" : "") + " (UTF-8 length " + p.length() + ")";
  }

  /**
   * A range's end: exactly, or a wide one by its sign and bit length.
   *
   * @param bound the end
   * @return the rendering
   */
  static String brief(SchemaReason.IntegerBound bound) {
    return switch (bound) {
      case SchemaReason.IntegerBound.Exact e -> String.valueOf(e.value());
      case SchemaReason.IntegerBound.Wide w -> (w.negative() ? "-" : "") + "<" + w.bits() + "-bit integer>";
    };
  }

  /**
   * A refused integer by its sign and its magnitude's bit length, never its digits.
   *
   * @param negative whether it is negative
   * @param bits its magnitude's bit length
   * @return the rendering
   */
  static String integer(boolean negative, long bits) {
    return (negative ? "a negative" : "an") + " integer of " + bits + " bits";
  }

  private static String escape(String s) {
    return s.chars().mapToObj(Diagnostics::escape).collect(Collectors.joining());
  }

  private static String escape(int c) {
    if (c == '"') return "\\\"";
    if (c == '\\') return "\\\\";
    if (c < ' ' || c == 0x7f) return "\\" + String.format("u%04x", c);
    return String.valueOf((char) c);
  }
}
