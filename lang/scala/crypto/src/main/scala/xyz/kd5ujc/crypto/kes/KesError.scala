package xyz.kd5ujc.crypto.kes

import xyz.kd5ujc.core.canonical.WireProjection
import xyz.kd5ujc.models.crypto_errors.KesErrorKind
import xyz.kd5ujc.models.{crypto_errors => wire}

/**
 * A KES refusal (docs/specs/kes.md section 5): a wrong size or parameter, a period outside `[0, total)`, a key at its
 * last period asked to evolve (`Exhausted`), or a key whose parts disagree. Its kind is generated from
 * `shared/schemas/crypto-errors.cddl`, and it projects onto its generated wire view ([[KesError.wireProjection]]);
 * [[message]] renders it for presentation only.
 */
enum KesError {
  case Malformed(reason: KesError.MalformedReason)

  /** A period outside `[first, total)`: `first` is 0, or the key's own period when evolving it forward. */
  case PeriodOutOfRange(period: Long, first: Long, total: Long)
  case Exhausted(period: Long)
  case InconsistentKey(reason: KesError.Inconsistency)

  def kind: KesErrorKind = this match {
    case Malformed(_)              => KesErrorKind.Malformed
    case PeriodOutOfRange(_, _, _) => KesErrorKind.PeriodOutOfRange
    case Exhausted(_)              => KesErrorKind.Exhausted
    case InconsistentKey(_)        => KesErrorKind.InconsistentKey
  }

  def message: String = this match {
    case Malformed(reason)                      => s"${reason.what}: ${reason.message}"
    case PeriodOutOfRange(period, first, total) => s"period $period is outside [$first, $total)"
    case Exhausted(period)                      => s"the key at period $period is at its last period"
    case InconsistentKey(reason)                => reason.message
  }
}

object KesError {

  /** An exact-width input of a KES operation. */
  enum Subject(val label: String, val view: wire.KesSubject) {
    case Seed extends Subject("KES seed", wire.KesSubject.Seed)
    case SigningKey extends Subject("KES signing key", wire.KesSubject.SigningKey)
    case VerifyingKey extends Subject("KES verifying key", wire.KesSubject.VerifyingKey)
    case Signature extends Subject("KES signature", wire.KesSubject.Signature)
  }

  enum MalformedReason {
    case Width(subject: Subject, expected: Long, actual: Long)

    /** A Cardano `SumKES` depth outside `[0, max]`. */
    case Depth(actual: Int, max: Int)

    /** A dilf4s sum tree height outside `[0, max]`. */
    case Height(actual: Int, max: Int)

    /** A dilf4s product's heights: negative, or summing to more than `max`. */
    case Heights(superHeight: Int, subHeight: Int, max: Int)

    /** A hash function whose digests are shorter than the construction needs. */
    case HashOutput(outputSize: Long, minimum: Long)

    /** What the refused value is, for presentation. */
    def what: String = this match {
      case Width(subject, _, _) => subject.label
      case Depth(_, _)          => "KES depth"
      case Height(_, _)         => "KES height"
      case Heights(_, _, _)     => "KES heights"
      case HashOutput(_, _)     => "KES hash"
    }

    def message: String = this match {
      case Width(_, expected, actual) => s"expected $expected bytes, got $actual"
      case Depth(actual, max)         => s"expected 0..$max, got $actual"
      case Height(actual, max)        => s"expected 0..$max, got $actual"
      case Heights(superHeight, subHeight, max) =>
        s"expected non-negative heights summing to at most $max, got ($superHeight, $subHeight)"
      case HashOutput(outputSize, minimum) => s"the hash has a $outputSize-byte output; at least $minimum required"
    }
  }

  /** A sum tree whose active leaf is meant: a sum key's own, or a product key's super or sub tree. */
  enum TreeRole(val label: String, val view: wire.KesTree) {
    case Sum extends TreeRole("active", wire.KesTree.Sum)
    case Super extends TreeRole("super", wire.KesTree.Super)
    case Sub extends TreeRole("sub", wire.KesTree.Sub)
  }

  /** How a signing key's parts disagree; `height` is that of the subtree where they do. */
  enum Inconsistency {

    /** The stored right seed does not regenerate the stored right subtree's key. */
    case RightSeed(height: Int)

    /** The right seed is erased exactly once the right half is in use, and at `period` it is not. */
    case RightSeedState(period: Long, height: Int)

    /** The active subtree's key is not the stored one. */
    case ActiveSubtree(height: Int)

    /** A leaf's seed does not give its stored verifying key. */
    case LeafKey

    /** A leaf that must be erased, in this tree, still holds a seed. */
    case LeafNotErased(tree: TreeRole)

    /** The leaf a signature needs is erased. */
    case ErasedLeaf(tree: TreeRole)

    /** A product key's super signature does not certify its sub tree. */
    case UncertifiedSubtree

    def message: String = this match {
      case RightSeed(height)              => s"the right seed at height $height does not match its root"
      case RightSeedState(period, height) => s"right seed state does not match period $period at height $height"
      case ActiveSubtree(height)          => s"active subtree root mismatch at height $height"
      case LeafKey                        => "leaf seed and verifying key disagree"
      case LeafNotErased(tree)            => s"the ${tree.label} leaf holds a seed it must have erased"
      case ErasedLeaf(tree)               => s"the ${tree.label} leaf is erased"
      case UncertifiedSubtree             => "the super signature does not certify the sub tree"
    }
  }

  private val malformedView: WireProjection[MalformedReason, wire.KesMalformedReason] = {
    case MalformedReason.Width(subject, expected, actual) => wire.KesMalformedReason.Width(subject.view, expected, actual)
    case MalformedReason.Depth(actual, max)               => wire.KesMalformedReason.Depth(actual.toLong, max)
    case MalformedReason.Height(actual, max)              => wire.KesMalformedReason.Height(actual.toLong, max)
    case MalformedReason.Heights(superHeight, subHeight, max) =>
      wire.KesMalformedReason.Heights(superHeight.toLong, subHeight.toLong, max)
    case MalformedReason.HashOutput(outputSize, minimum) => wire.KesMalformedReason.HashOutput(outputSize, minimum)
  }

  private val inconsistencyView: WireProjection[Inconsistency, wire.KesInconsistency] = {
    case Inconsistency.RightSeed(height)              => wire.KesInconsistency.RightSeed(height)
    case Inconsistency.RightSeedState(period, height) => wire.KesInconsistency.RightSeedState(period, height)
    case Inconsistency.ActiveSubtree(height)          => wire.KesInconsistency.ActiveSubtree(height)
    case Inconsistency.LeafKey                        => wire.KesInconsistency.LeafKey
    case Inconsistency.LeafNotErased(tree)            => wire.KesInconsistency.LeafNotErased(tree.view)
    case Inconsistency.ErasedLeaf(tree)               => wire.KesInconsistency.ErasedLeaf(tree.view)
    case Inconsistency.UncertifiedSubtree             => wire.KesInconsistency.UncertifiedSubtree
  }

  /** The wire view of a refusal: what a vector pins (conformance.md section 6). */
  given wireProjection: WireProjection[KesError, wire.KesError] = {
    case Malformed(reason)                      => wire.KesError.Malformed(malformedView.wire(reason))
    case PeriodOutOfRange(period, first, total) => wire.KesError.PeriodOutOfRange(period, first, total)
    case Exhausted(period)                      => wire.KesError.Exhausted(period)
    case InconsistentKey(reason)                => wire.KesError.InconsistentKey(inconsistencyView.wire(reason))
  }
}
