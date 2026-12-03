package xyz.kd5ujc.core.canonical

/**
 * How a native error type of the reference projects onto its generated wire view (conformance.md section 6): the view
 * is what a vector pins and what the codec writes; the native type keeps what CDDL cannot hold (a retained foreign
 * cause). Each native family's instance is one exhaustive match over its cases, so a case added to the native type does
 * not compile until it projects.
 */
trait WireProjection[-N, +W] {

  /** The wire view of `native`. */
  def wire(native: N): W
}

object WireProjection {

  /** The projection of `N` onto `W` in scope. */
  def apply[N, W](using p: WireProjection[N, W]): WireProjection[N, W] = p
}
