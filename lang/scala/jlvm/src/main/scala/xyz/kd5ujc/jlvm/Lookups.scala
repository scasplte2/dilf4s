package xyz.kd5ujc.jlvm

import cats.syntax.all._

import scala.annotation.tailrec

import xyz.kd5ujc.core.canonical.CanonicalValue._
import xyz.kd5ujc.core.canonical.{CanonicalValue, ValueKind}
import xyz.kd5ujc.jlvm.JlvmError._

/**
 * `missing` and `missing_some`: which data paths are absent (null). Paths resolve as plain `var` paths do (inside a
 * callback, the element first), never as bindings.
 */
object Lookups {

  /** Reads a path with the gas left: the value and what the maps it searched cost ([[Walk]]), or [[Unpaid]]. */
  type Data = (Vector[String], Gas) => Walk | Unpaid

  /** A lookup whose arguments are checked: the keys it looks up, and what it returns given those that are absent. */
  enum Request {
    case Missing(keys: Vector[CText])

    /** Empty when at least `minimum` keys are present, else the missing keys. */
    case MissingSome(minimum: BigInt, keys: Vector[CText])

    def keys: Vector[CText]

    def result(gone: Vector[CText]): Either[JlvmError, CanonicalValue] = this match {
      case Missing(_) => Values.array(Op.Missing, gone)
      case MissingSome(minimum, all) =>
        Values.array(Op.MissingSome, if (BigInt(all.size - gone.size) >= minimum) Vector.empty else gone)
    }
  }

  /** What reading every key cost, and those absent, in order. */
  final case class Absent(cost: Gas, keys: Vector[CText])

  /** The values a lookup reads as paths, unchecked: what its charge is computed from, before any is parsed. */
  def paths(op: Op, args: Vector[CanonicalValue]): Vector[CanonicalValue] =
    (op, args) match {
      case (Op.Missing, Vector(CArray(ks)))        => ks
      case (Op.Missing, ks)                        => ks
      case (Op.MissingSome, Vector(_, CArray(ks))) => ks
      case _                                       => Vector.empty
    }

  /**
   * The lookup `op` asks for: its arguments checked before any path is read, `missing_some`'s minimum before its keys,
   * and those in order up to the first that `key` refuses.
   */
  def requested(
    op:   Op,
    args: Vector[CanonicalValue],
    key:  (Op, CanonicalValue) => Either[JlvmError, CText] = textKey
  ): Either[JlvmError, Request] = {
    // the arguments themselves, or one array argument holding them (a defined form, as `count([array])`)
    def keys(vs: Vector[CanonicalValue]): Either[JlvmError, Vector[CText]] =
      (vs match {
        case Vector(CArray(ks)) => ks
        case ks                 => ks
      }).traverse(key(op, _))
    (op, args) match {
      case (Op.Missing, ks) => keys(ks).map(Request.Missing(_))
      case (Op.MissingSome, Vector(min, ks @ CArray(_))) =>
        Values.integer(op, min).flatMap(n => keys(Vector(ks)).map(Request.MissingSome(n, _)))
      case (Op.MissingSome, _) => JlvmError.Arity(op, ArgumentCount.Exactly(2), args.size).asLeft
      case (other, _)          => JlvmError.Malformed(MalformedReason.UnsupportedOperation(other, OperationForm.Lookup)).asLeft
    }
  }

  private def textKey(op: Op, v: CanonicalValue): Either[JlvmError, CText] = v match {
    case t: CText => t.asRight
    case other    => JlvmError.Type(op, TypeReason.Expected(Vector(ValueKind.Text), ValueKind.of(other), Role.Key)).asLeft
  }

  /**
   * Which of `keys` the data does not hold, with `left` to spend: each key in order pays for its segments at
   * `perSegment`, counted as a written path's ([[Values.pathCount]]), then for the maps it is looked up in. The first
   * charge `left` cannot pay ends the lookup, [[Unpaid]]: no later key is read.
   */
  def absent(keys: Vector[CText], left: Gas, perSegment: Gas, data: Data): Absent | Unpaid = {
    @tailrec
    def go(i: Int, spent: Gas, gone: Vector[CText]): Absent | Unpaid =
      if (i >= keys.size) Absent(spent, gone)
      else {
        val path = if (keys(i).value.isEmpty) Vector.empty else VarRef.segments(keys(i).value)
        val paid = spent + perSegment * Values.pathCount(path)
        if (paid <= left)
          data(path, left - paid) match {
            case Walk(cost, value) => go(i + 1, paid + cost, if (value == CNull) gone :+ keys(i) else gone)
            case Unpaid(needed)    => Unpaid(paid + needed)
          }
        else Unpaid(paid)
      }
    go(0, Gas.Zero, Vector.empty)
  }
}
