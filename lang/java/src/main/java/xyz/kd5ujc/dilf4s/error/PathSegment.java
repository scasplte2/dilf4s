package xyz.kd5ujc.dilf4s.error;

/** One step of a path from the root ({@code path-segment}): a map key or object member, previewed, or an index. */
public sealed interface PathSegment permits PathSegment.Key, PathSegment.Index {

  /**
   * A map key or object member.
   *
   * @param key the key, previewed
   */
  record Key(Preview key) implements PathSegment {}

  /**
   * An array element.
   *
   * @param index its index, from 0
   */
  record Index(long index) implements PathSegment {}
}
