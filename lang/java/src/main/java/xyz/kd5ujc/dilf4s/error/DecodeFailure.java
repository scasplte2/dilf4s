package xyz.kd5ujc.dilf4s.error;

import java.util.stream.Collectors;

/**
 * A decoder's refusal of a canonical value as its model's shape: where, from the root, and why. Its path segments are
 * previews of map keys and {@code [i]} array indices, outermost first, as the reference holds them.
 *
 * @param path where, from the root: an empty path is the value itself
 * @param reason why
 */
public record DecodeFailure(java.util.List<Preview> path, DecodeReason reason) {

  /** The path as given, copied unmodifiable (null kept as null: a record's constructor never throws). */
  public DecodeFailure {
    path = path == null ? null : java.util.Collections.unmodifiableList(new java.util.ArrayList<>(path));
  }

  /**
   * The refusal, for presentation: the path's segments joined by {@code .} ({@code <root>} when empty), then the reason.
   *
   * @return the message
   */
  public String message() {
    return (path.isEmpty() ? "<root>" : path.stream().map(Diagnostics::brief).collect(Collectors.joining("."))) + ": " + reason.message();
  }
}
