package xyz.kd5ujc.benchmarks

import cats.syntax.all._

import xyz.kd5ujc.accumulators.merkle.MerkleError
import xyz.kd5ujc.accumulators.trie.TrieError
import xyz.kd5ujc.core.canonical.{CanonicalError, Cbor, Preview}
import xyz.kd5ujc.crypto.sigma.SigmaError
import xyz.kd5ujc.crypto.signing.CryptoError
import xyz.kd5ujc.crypto.vrf.VrfError
import xyz.kd5ujc.jlvm.{JlvmError, Op}
import xyz.kd5ujc.numerics.ArithmeticError

/**
 * A benchmark fixture built from fixed inputs was refused: the refusal is retained as its typed cause, never rendered
 * to text. Building the cases fails with it, so no case is timed on a stand-in.
 */
final case class FixtureFailure(error: FixtureFailure.Cause) extends RuntimeException {
  override def getMessage: String = error.toString
}

object FixtureFailure {
  type Cause = CanonicalError | Cbor.TooLarge | JlvmError | ArithmeticError | CryptoError | VrfError | SigmaError | MerkleError |
    TrieError | FixtureInvariant

  /** The fixture, or this failure with its cause. */
  def get[E <: Cause, A](e: Either[E, A]): A = e.leftMap(FixtureFailure(_)).toTry.get
}

/** A fixture the benchmarks read from the committed vectors that is not there, or does not decode. */
enum FixtureInvariant {
  case MissingVector(op: Op)
  case MalformedVector(encoding: Preview)
  case UnknownErrorKind(wire: Preview)
}
