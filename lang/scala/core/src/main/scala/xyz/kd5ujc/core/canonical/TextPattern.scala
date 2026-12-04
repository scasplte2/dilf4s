package xyz.kd5ujc.core.canonical

import scala.util.matching.Regex

/**
 * A `.regexp` pattern of the profile (`profile-pattern` of `shared/schemas/codec-errors.cddl`): the only patterns a
 * generated codec matches, so a refusal names one by its case, never by its text (the Rust SDK's `TextPattern`).
 */
enum TextPattern(val regex: Regex) {

  /** `([0-9a-f]{2})*`: lowercase hex of whole bytes. */
  case Hex extends TextPattern("([0-9a-f]{2})*".r)

  /** `0x([0-9a-f]{2})*`: the same, `0x`-prefixed. */
  case Hex0x extends TextPattern("0x([0-9a-f]{2})*".r)

  /** `0|[1-9][0-9]*`: a non-negative decimal without leading zeros. */
  case Decimal extends TextPattern("0|[1-9][0-9]*".r)

  /** The versioned trie's state-key grammar (versioned-trie.md section 2), without its length limits. */
  case StateKey extends TextPattern("[a-z0-9][a-z0-9._-]*(/[a-z0-9][a-z0-9._-]*)*".r)

  /** Whether `text` matches the whole pattern. */
  def matches(text: String): Boolean = regex.matches(text)
}
