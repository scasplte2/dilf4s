package xyz.kd5ujc.dilf4s.error;

import java.util.stream.Collectors;

/**
 * A decoder's refusal of a canonical value as its model's shape: where, from the root, and why. Its path segments are
 * typed ({@link PathSegment}): a map key, previewed, or an array index, outermost first, as the reference holds them.
 *
 * @param path where, from the root: an empty path is the value itself
 * @param reason why
 */
public record DecodeFailure(java.util.List<PathSegment> path, DecodeReason reason) {

  /** The path as given, copied unmodifiable (null kept as null: a record's constructor never throws). */
  public DecodeFailure {
    path = path == null ? null : java.util.Collections.unmodifiableList(new java.util.ArrayList<>(path));
  }

  /**
   * The refusal, for presentation: the path's segments (a key's brief preview, an index as {@code [i]}) joined by
   * {@code .} ({@code <root>} when empty), then the reason.
   *
   * @return the message
   */
  public String message() {
    return (path.isEmpty() ? "<root>" : path.stream().map(DecodeFailure::brief).collect(Collectors.joining("."))) + ": " + reason.message();
  }

  private static String brief(PathSegment segment) {
    return switch (segment) {
      case PathSegment.Key k -> Diagnostics.brief(k.key());
      case PathSegment.Index i -> "[" + i.index() + "]";
    };
  }
}
