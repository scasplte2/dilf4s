package xyz.kd5ujc.jlvm.difffuzz

import xyz.kd5ujc.core.canonical.CanonicalValue
import xyz.kd5ujc.jlvm.{JlvmErrorKind, Op, Site}
import xyz.kd5ujc.models.codec_errors.ValueKind
import xyz.kd5ujc.models.{hash_errors => hashViews, jlvm_errors => views, proofs_errors => proofViews}

import io.circe.Json
import io.circe.syntax._

/**
 * Inputs on which the model is known to refuse for another reason than the reference, Rust and TypeScript, which agree with
 * each other (docs/guides/parity.md, "On these inputs, which no row holds"). Each is recognized by the refused call's
 * exact arguments and by both sides' whole errors, and only an outcome is ever excused: the program and the gas must
 * still agree. A run counts each one it meets.
 *
 * Both sides' errors are written out here from the specification (docs/specs/jlvm.md section 6, trie.md section 1), payloads
 * and limits included, and nothing of the operations' own code is asked for them: an implementation whose refusal changes no
 * longer gives the error expected of it. The arguments alone are found with the reference's own steps ([[Trace]]), so a wrong
 * argument is seen on every call but one of these.
 */
enum KnownDifference(val label: String) {

  /** `poseidon` of one empty array: no input to the model, an array where bytes are due to the others. */
  case PoseidonEmptyArray extends KnownDifference("poseidon of one empty array")

  /** A Merkle verifier given more than four arguments: too many to the model, the heads' refusal or no profile to the others. */
  case MerkleArguments extends KnownDifference("a Merkle verifier of five arguments or more")

  /** A trie mode whose width is past a signed 32-bit integer: a width out of range to the model, no mode to the others. */
  case TrieModeWidth extends KnownDifference("a trie mode's width past 32 bits")
}

object KnownDifference {

  import views.JlvmError.{Arity, Crypto, Domain, Type}

  /** A known difference on one call: what the reference refuses it with, and what the model does. */
  final case class Expected(difference: KnownDifference, reference: views.JlvmError, model: views.JlvmError)

  private val calls: Set[Site] =
    Set(Op.Poseidon, Op.MerkleVerify, Op.MerkleConsistencyVerify, Op.TrieVerify, Op.TriePrefixVerify, Op.TrieRangeVerify)

  private def kind(v: CanonicalValue): ValueKind = v match {
    case CanonicalValue.CNull        => ValueKind.Null
    case CanonicalValue.CBool(_)     => ValueKind.Bool
    case CanonicalValue.CInt(_)      => ValueKind.Int
    case CanonicalValue.CRational(_) => ValueKind.Rational
    case CanonicalValue.CText(_)     => ValueKind.Text
    case CanonicalValue.CBytes(_)    => ValueKind.Bytes
    case CanonicalValue.CArray(_)    => ValueKind.Array
    case CanonicalValue.CMap(_)      => ValueKind.Map
  }

  /** The bytes of a SHA-256 digest, and the most leaves a tree has, 2^63 - 1. */
  private val DigestBytes = 32L
  private val MaxTreeSize = (BigInt(1) << 63) - 1

  /**
   * How a trusted head is refused, if it is: it is a map of exactly `root` and `size`, its root bytes, those a digest's
   * width, and its size an integer from 0 to [[MaxTreeSize]], in that order.
   */
  private def headRefusal(op: Op, which: views.JlvmTreeHead)(head: CanonicalValue): Option[views.JlvmError] = {
    val role = views.JlvmRole.HeadRoot(which)
    head match {
      case CanonicalValue.CMap(m) if m.size == 2 =>
        (m.get("root"), m.get("size")) match {
          case (Some(CanonicalValue.CBytes(root)), Some(_)) if root.size != DigestBytes =>
            val width = hashViews.HashError.InvalidLength(hashViews.HashAlgorithm.Sha256, DigestBytes, root.size)
            Some(Crypto(op, views.JlvmCryptoReason.Refused(role), Some(views.JlvmCryptoCause.Hash(width))))
          case (Some(CanonicalValue.CBytes(_)), Some(CanonicalValue.CInt(n))) if n >= 0 && n <= MaxTreeSize => None
          case (Some(CanonicalValue.CBytes(_)), Some(_)) => Some(Crypto(op, views.JlvmCryptoReason.TreeSize(which), None))
          case (Some(root), Some(_)) => Some(Type(op, views.JlvmTypeReason.Expected(Vector(ValueKind.Bytes), kind(root), role)))
          case (None, _) | (_, None) => Some(Crypto(op, views.JlvmCryptoReason.TreeHead(which), None))
        }
      case _ => Some(Crypto(op, views.JlvmCryptoReason.TreeHead(which), None))
    }
  }

  /**
   * A Merkle call of too many arguments, as the reference refuses it: at the first of its `heads` that is refused, and
   * else for its profile, which no argument list longer than one names.
   */
  private def merkle(call: Call, heads: views.JlvmTreeHead*): Expected =
    Expected(
      MerkleArguments,
      heads.toVector
        .zip(call.args)
        .flatMap { case (which, head) => headRefusal(call.op, which)(head) }
        .headOption
        .getOrElse(Domain(call.op, views.JlvmDomainReason.MerkleProfile)),
      Arity(call.op, views.JlvmArgumentCount.Between(3L, 4L), call.args.size.toLong)
    )

  /** The widest key of a fixed mode and of a variable one, in bytes (trie.md section 1). */
  private val MaxFixedWidth = 1024L
  private val MaxVariableWidth = 65535L

  /** The bound the model names for a mode of this shape whose width is past a signed 32-bit integer. */
  private def width(mode: CanonicalValue): Option[proofViews.TrieKeyReason] = mode match {
    case CanonicalValue.CMap(m) =>
      m.toList match {
        case List(("fixed", CanonicalValue.CInt(n))) if !n.isValidInt =>
          Some(proofViews.TrieKeyReason.FixedWidth(MaxFixedWidth))
        case List(("variable", CanonicalValue.CInt(n))) if !n.isValidInt =>
          Some(proofViews.TrieKeyReason.VariableWidth(MaxVariableWidth))
        case _ => None
      }
    case _ => None
  }

  private def trie(call: Call, arity: Int): Option[Expected] =
    call.args.headOption.filter(_ => call.args.size == arity).flatMap(width).map { reason =>
      Expected(
        TrieModeWidth,
        Domain(call.op, views.JlvmDomainReason.TrieModeShape),
        Domain(call.op, views.JlvmDomainReason.TrieMode(reason))
      )
    }

  /** The known difference on this call, if its arguments are ones that have it. */
  def of(call: Call): Option[Expected] = (call.op, call.args) match {
    case (Op.Poseidon, Vector(CanonicalValue.CArray(Vector()))) =>
      Some(
        Expected(
          PoseidonEmptyArray,
          Type(Op.Poseidon, views.JlvmTypeReason.Expected(Vector(ValueKind.Bytes), ValueKind.Array, views.JlvmRole.Input(0L))),
          Arity(Op.Poseidon, views.JlvmArgumentCount.Between(1L, 4L), 0L)
        )
      )
    case (Op.MerkleVerify, args) if args.size > 4 => Some(merkle(call, views.JlvmTreeHead.Head))
    case (Op.MerkleConsistencyVerify, args) if args.size > 4 =>
      Some(merkle(call, views.JlvmTreeHead.OldHead, views.JlvmTreeHead.NewHead))
    case (Op.TrieVerify | Op.TriePrefixVerify, _) => trie(call, 5)
    case (Op.TrieRangeVerify, _)                  => trie(call, 6)
    case _                                        => None
  }

  /**
   * The known difference that explains the two outcomes: the call `refused` finds has one, and each side's error is
   * exactly its side's. The call is looked for only when both are errors of an operation that has one.
   */
  def between(refused: => Option[Call], reference: Record.Outcome, model: Record.Outcome): Option[KnownDifference] =
    (reference, model) match {
      case (Record.Outcome.Error(theirs), Record.Outcome.Error(its))
          if theirs != its && Record.site(theirs) == Record.site(its) && Record.site(theirs).exists(calls.contains) =>
        refused.flatMap(of).filter(e => e.reference == theirs && e.model == its).map(_.difference)
      case _ => None
    }
}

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

/** Where the model's record differs from the reference's, and the known difference that explains its outcome, if one does. */
final case class ModelVerdict(diffs: Set[Diff], known: Option[KnownDifference])

object ModelVerdict {

  val label: String = "lean"

  /**
   * The model's reply to a case of limit `limit` against the reference's record. `refused` finds the call the reference's
   * error refuses ([[Trace.refused]]).
   *
   * A case the model says costs over its cap ([[CapRecord.Cap]]) must be one whose limit is past the cap, and the gas the
   * reference reports must be past it too: running out at a limit is running past it at every higher one. Rust's and
   * TypeScript's gas is compared with the reference's, so theirs must be as well.
   */
  def of(refused: => Option[Call], limit: Option[Long], reference: Either[Fault, Record], reply: ModelReply): ModelVerdict =
    (reference, reply) match {
      case (_, ModelReply.Excluded(_) | ModelReply.Faulted(Fault.Late())) => ModelVerdict(Set.empty, None)
      case (Left(_), _)                                                   => ModelVerdict(Set(Diff("scala", Field.Fault)), None)
      case (_, ModelReply.Faulted(_))                                     => ModelVerdict(Set(Diff(label, Field.Fault)), None)
      case (Right(a), ModelReply.OverCap(b)) =>
        ModelVerdict(
          Set(
            Option.when(a.program != b.program)(Diff(label, Field.Program)),
            Option.unless(b.overCap == CapRecord.Cap && limit.exists(_ > CapRecord.Cap))(Diff(label, Field.Outcome)),
            Option.unless(a.gasUsed > CapRecord.Cap)(Diff(label, Field.Gas))
          ).flatten,
          None
        )
      case (Right(a), ModelReply.Answered(b)) =>
        val known = KnownDifference.between(refused, a.outcome, b.outcome)
        ModelVerdict(
          Set(
            Option.when(a.program != b.program)(Diff(label, Field.Program)),
            Option.when(a.outcome != b.outcome && known.isEmpty)(Diff(label, Field.Outcome)),
            Option.when(a.gasUsed != b.gasUsed)(Diff(label, Field.Gas))
          ).flatten,
          known
        )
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
  excluded: Map[(CaseSource, Exclusion), Long] = Map.empty,
  known:    Map[KnownDifference, Long] = Map.empty
) {

  private def add[K](m: Map[K, Long], k: K): Map[K, Long] = m.updatedWith(k)(n => Some(n.getOrElse(0L) + 1))

  /** The cases whose whole records were compared: answered by the model, and run by the reference. */
  def compared: Long = bySource.values.sum

  /** The cases compared at all: whole, or, past the most gas the model runs a case to, by their program and that bound. */
  def judged: Long = compared + overCap.values.sum

  def count(
    source:    CaseSource,
    root:      Option[Op],
    known:     Option[KnownDifference],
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
        byRoot = root.fold(byRoot)(add(byRoot, _)),
        known = known.fold(this.known)(add(this.known, _))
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
      s"  not given to it: ${shown(excluded, { case (source, rule) => s"${rule.label} (${source.wire})" })}",
      s"  known differences: ${KnownDifference.values.toList.map(k => s"${k.label} ${known.getOrElse(k, 0L)}").mkString(", ")}"
    )
  }
}
