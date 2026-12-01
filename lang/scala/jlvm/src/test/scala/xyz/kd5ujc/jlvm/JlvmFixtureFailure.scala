package xyz.kd5ujc.jlvm

import xyz.kd5ujc.core.canonical.{CanonicalError, Cbor, DecodeFailure}
import xyz.kd5ujc.crypto.sigma.SigmaError

/** A test fixture's own shape that the suite cannot use, by what it is. */
enum FixtureShape {

  /** A metakit zk vector whose `args` is not an array. */
  case ZkVector(op: Op, args: xyz.kd5ujc.core.canonical.ValueKind)

  /** No metakit zk vector of this operation verifies. */
  case NoValidVector(op: Op)
}

/**
 * A fixture the tests build that the code under test refuses: the typed refusal is retained as it is, never rendered to
 * text and parsed back. It fails the test that built the fixture.
 */
final case class JlvmFixtureFailure(error: JlvmFixtureFailure.Refusal) extends RuntimeException {
  override def getMessage: String = error.toString
}

object JlvmFixtureFailure {
  type Refusal = JlvmError | CanonicalError | DecodeFailure | Cbor.TooLarge | SigmaError | FixtureShape

  /** The fixture's value, or the test fails with its typed refusal. */
  def value[E <: Refusal, A](e: Either[E, A]): A = e.left.map(JlvmFixtureFailure(_)).toTry.get
}
