package xyz.kd5ujc.jlvm

import xyz.kd5ujc.core.canonical.{CanonicalError, Cbor, DecodeFailure}
import xyz.kd5ujc.crypto.sigma.SigmaError

/** A test fixture's own shape that the suite cannot use, by what it is. */
enum FixtureShape {

  /** A metakit case's row, by index, naming in `field` something that is not one of its set. */
  case UnknownName(row: Int, field: MetakitField, wire: xyz.kd5ujc.core.canonical.Preview)

  /** No metakit zk vector of this operation verifies. */
  case NoValidVector(op: Op)

  /** A metakit call of `op` with other than `expected` arguments. */
  case Arguments(op: Op, expected: Int, actual: Int)

  /** A metakit call's argument, by position, that is not the `0x`-hex text, integer or array its operation takes. */
  case HexArgument(op: Op, index: Int)
  case IntegerArgument(op: Op, index: Int)
  case ArrayArgument(op: Op, index: Int)

  /** A metakit call's argument, by position, that is empty where the fixture needs an element of it. */
  case EmptyArgument(op: Op, index: Int)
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
