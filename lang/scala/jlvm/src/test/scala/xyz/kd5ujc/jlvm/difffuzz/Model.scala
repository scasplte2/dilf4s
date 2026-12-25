package xyz.kd5ujc.jlvm.difffuzz

import xyz.kd5ujc.jlvm.{JlvmErrorKind, Op}

import io.circe.Json
import io.circe.syntax._

/**
 * Why a case is not given to the model: a rule on the case as written, and never on anything a runner does with it, the
 * reference included. Whatever else the model is slow on is given to it, and a case it does not answer in time is a fault.
 */
enum Exclusion(val label: String) {

  /**
   * A program or data given as more than [[Exclusion.MaxEncodedBytes]] bytes of canonical CBOR. The model's decoder measures
   * the bytes left at each container's head, so its time grows with their square. Text of any length is given to it.
   */
  case LongEncoding extends Exclusion("canonical CBOR over 2^16 bytes")
}

object Exclusion {

  val MaxEncodedBytes: Long = 1L << 16

  /** The rule that keeps `c` from the model, if one does. */
  def of(c: FuzzCase): Option[Exclusion] = {
    val form = c.source match {
      case FuzzCase.Source.Form(bytes) => bytes.size
      case FuzzCase.Source.Surface(_)  => 0L
    }
    Option.when(form > MaxEncodedBytes || c.dataCbor.exists(_.size > MaxEncodedBytes))(Exclusion.LongEncoding)
  }
}

/**
 * The Lean model's part in a case (formal/DiffRunner.lean, over `evaluateInputs`, the function its theorems are about): its
 * record, that the case costs more than the most gas it runs one to, its fault, or the rule that kept the case from it.
 */
enum ModelReply {
  case Answered(record: Record)
  case OverCap(record: CapRecord)
  case Faulted(fault: Fault)
  case Excluded(rule: Exclusion)
}

object ModelReply {

  def json(r: ModelReply): Json = r match {
    case Answered(record) => Record.json(record)
    case OverCap(record)  => CapRecord.json(record)
    case Faulted(fault)   => Json.obj("fault" -> fault.toString.asJson)
    case Excluded(rule)   => Json.obj("excluded" -> rule.label.asJson)
  }
}

object ModelVerdict {

  /**
   * Where the model's reply to a case of limit `limit` differs from the reference's record.
   *
   * A case the model says costs over its cap ([[CapRecord.Cap]]) must be one whose limit is past the cap, and the gas the
   * reference reports must be past it too: running out at a limit is running past it at every higher one. Rust's and
   * TypeScript's gas is compared with the reference's, so theirs must be as well.
   */
  def of(limit: Option[Long], reference: Either[Fault, Record], reply: ModelReply): Set[Diff] =
    (reference, reply) match {
      case (_, ModelReply.Excluded(_) | ModelReply.Faulted(Fault.Late())) => Set.empty
      case (Left(_), _)                                                   => Set(Diff(Side.Scala, Field.Fault))
      case (_, ModelReply.Faulted(_))                                     => Set(Diff(Side.Lean, Field.Fault))
      case (Right(a), ModelReply.OverCap(b)) =>
        Set(
          Option.when(a.program != b.program)(Diff(Side.Lean, Field.Program)),
          Option.unless(b.overCap == CapRecord.Cap && limit.exists(_ > CapRecord.Cap))(Diff(Side.Lean, Field.Outcome)),
          Option.unless(a.gasUsed > CapRecord.Cap)(Diff(Side.Lean, Field.Gas))
        ).flatten
      case (Right(a), ModelReply.Answered(b)) =>
        Set(
          Option.when(a.program != b.program)(Diff(Side.Lean, Field.Program)),
          Option.when(a.outcome != b.outcome)(Diff(Side.Lean, Field.Outcome)),
          Option.when(a.gasUsed != b.gasUsed)(Diff(Side.Lean, Field.Gas))
        ).flatten
    }
}

/** What the model's part of a run covered. */
final case class ModelStats(
  bySource: Map[CaseSource, Long] = Map.empty,
  byRoot:   Map[Op, Long] = Map.empty,
  values:   Long = 0,
  errors:   Map[JlvmErrorKind, Long] = Map.empty,
  faults:   Long = 0,
  late:     Long = 0,
  overCap:  Map[CaseSource, Long] = Map.empty,
  unpaired: Long = 0,
  excluded: Map[(CaseSource, Exclusion), Long] = Map.empty
) {

  private def add[K](m: Map[K, Long], k: K): Map[K, Long] = m.updatedWith(k)(n => Some(n.getOrElse(0L) + 1))

  /** The cases whose whole records were compared: answered by the model, and run by the reference. */
  def compared: Long = bySource.values.sum

  /** The cases compared at all: whole, or, past the most gas the model runs a case to, by their program and that bound. */
  def judged: Long = compared + overCap.values.sum

  def count(
    source:    CaseSource,
    root:      Option[Op],
    reference: Either[Fault, Record],
    reply:     ModelReply
  ): ModelStats = (reply, reference) match {
    case (ModelReply.Excluded(rule), _)                            => copy(excluded = add(excluded, (source, rule)))
    case (ModelReply.Faulted(Fault.Late()), _)                     => copy(late = late + 1)
    case (ModelReply.Faulted(_), _)                                => copy(faults = faults + 1)
    case (ModelReply.Answered(_) | ModelReply.OverCap(_), Left(_)) => copy(unpaired = unpaired + 1)
    case (ModelReply.OverCap(_), Right(_))                         => copy(overCap = add(overCap, source))
    case (ModelReply.Answered(record), Right(_)) =>
      val counted = copy(
        bySource = add(bySource, source),
        byRoot = root.fold(byRoot)(add(byRoot, _))
      )
      record.outcome match {
        case Record.Outcome.Value(_) => counted.copy(values = values + 1)
        case Record.Outcome.Error(e) => counted.copy(errors = add(errors, e.kind))
      }
  }

  def lines: List[String] = {
    def shown[K](m: Map[K, Long], label: K => String): String =
      if (m.isEmpty) "none" else m.toList.map { case (k, n) => label(k) -> n }.sorted.map { case (k, n) => s"$k $n" }.mkString(", ")
    List(
      s"compared with the Lean model: $compared; by source: ${shown(bySource, _.wire)}",
      s"  its outcomes: value $values, error: ${shown(errors, _.wire)}; faults: $faults; cut off by the deadline: $late",
      s"  over 2^24 gas, where it stops, their program and that bound compared: ${overCap.values.sum}; by source: ${shown(overCap, _.wire)}",
      s"  answered with no reference record to compare: $unpaired",
      s"  operations never at the root: ${shown(Op.values.toVector.filterNot(byRoot.contains).map(_ -> 0L).toMap, _.wire)}",
      s"  not given to it: ${shown(excluded, { case (source, rule) => s"${rule.label} (${source.wire})" })}"
    )
  }
}
