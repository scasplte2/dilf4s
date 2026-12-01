package xyz.kd5ujc.accumulators

/** Test fixtures that must build: a refusal stops the suite with the typed error retained, never its rendering. */
object ProofFixture {

  final case class Failure[E](error: E) extends RuntimeException(s"invalid fixture: $error")

  def get[E, A](e: Either[E, A]): A = e.fold(err => throw Failure(err), identity)
}
