package xyz.kd5ujc.jlvm.difffuzz

import scala.annotation.tailrec

import xyz.kd5ujc.core.canonical.CanonicalValue
import xyz.kd5ujc.jlvm._

/** A cryptographic operation applied to its evaluated arguments. */
final case class Call(op: Op, args: Vector[CanonicalValue])

/**
 * The reference's semantics run step by step, to see the arguments a cryptographic operation was given: an error names its
 * operation, never what it refused, and a [[KnownDifference]] holds for exact arguments. It counts no gas, so it is for a
 * case the reference has run within its limit, whose steps it takes again.
 */
final class Trace(crypto: CryptoOps) {

  import Trace.Frame

  /** The last cryptographic call `c`'s evaluation makes, if a refusal ends it: the refused one, when the error names one. */
  def refused(c: FuzzCase): Option[Call] =
    for {
      (root, scope) <- Evaluate.compiled(c)
      semantics = new Semantics(GasSchedule.Latest, crypto, Kernels.Default)
      call <- run(semantics, Step.Eval(root, scope, Step.Done(_)), Nil, None)
    } yield call

  @tailrec
  private def run(semantics: Semantics, step: Step, frames: List[Frame], last: Option[Call]): Option[Call] =
    step match {
      case Step.Fail(_)               => last
      case Step.Charge(_, next)       => run(semantics, next(), frames, last)
      case Step.ChargeWithin(_, next) => run(semantics, next(), frames, last)
      case Step.Metered(work) =>
        work(GasLimit.Max.amount) match {
          case Paid(_, next) => run(semantics, next(), frames, last)
          case Unpaid(_)     => None
        }
      case Step.Eval(Node.Crypto(op, args), scope, k) =>
        args match {
          case first +: left =>
            val waiting = Frame.Arguments(op, left, scope, Vector.empty) :: Frame.Continue(k) :: frames
            run(semantics, Step.Eval(first, scope, Step.Done(_)), waiting, last)
          case _ => run(semantics, semantics.start(Node.Crypto(op, args), scope), Frame.Continue(k) :: frames, Some(Call(op, Vector.empty)))
        }
      case Step.Eval(node, scope, k) => run(semantics, semantics.start(node, scope), Frame.Continue(k) :: frames, last)
      case Step.Done(v) =>
        frames match {
          case Nil                       => None
          case Frame.Continue(k) :: rest => run(semantics, k(v), rest, last)
          case Frame.Arguments(op, left, scope, before) :: rest =>
            val args = before :+ v
            left match {
              case next +: after =>
                run(semantics, Step.Eval(next, scope, Step.Done(_)), Frame.Arguments(op, after, scope, args) :: rest, last)
              case _ => run(semantics, semantics.start(Node.Crypto(op, args.map(Node.Const(_))), scope), rest, Some(Call(op, args)))
            }
        }
    }
}

object Trace {

  /** What waits for a value: the semantics' own continuation, or a cryptographic call's arguments still to evaluate. */
  private enum Frame {
    case Continue(k: CanonicalValue => Step)
    case Arguments(op: Op, left: Vector[Node], scope: Scope, before: Vector[CanonicalValue])
  }
}
