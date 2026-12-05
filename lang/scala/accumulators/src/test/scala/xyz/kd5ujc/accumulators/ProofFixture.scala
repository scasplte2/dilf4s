package xyz.kd5ujc.accumulators

import xyz.kd5ujc.core.canonical.{Canonical, WireProjection}
import xyz.kd5ujc.core.circe.CanonicalCirce

import io.circe.Json

/** Test fixtures that must build: a refusal stops the suite with the typed error retained, never its rendering. */
object ProofFixture {

  final case class Failure[E](error: E) extends RuntimeException(s"invalid fixture: $error")

  def get[E, A](e: Either[E, A]): A = e.fold(err => throw Failure(err), identity)

  /**
   * A refusal as a vector row holds it (conformance.md section 3): the native error projected whole onto its generated
   * wire view, written as that view's canonical value; one that does not encode stops the generator with its cause.
   */
  def wireJson[N, W](native: N)(using p: WireProjection[N, W], c: Canonical[W]): Json = canonicalJson(p.wire(native))

  /** A generated wire value (a family the reference does not hold natively) as a row holds it. */
  def canonicalJson[W](value: W)(using c: Canonical[W]): Json = get(c.canonical(value).flatMap(CanonicalCirce.toCirce))
}
