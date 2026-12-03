package xyz.kd5ujc.crypto.keys

import xyz.kd5ujc.core.canonical.WireProjection
import xyz.kd5ujc.crypto.signing.CryptoError
import xyz.kd5ujc.models.crypto_errors.KeyErrorKind
import xyz.kd5ujc.models.{crypto_errors => wire}

enum KeyError {
  case InvalidEntropy(actualBytes: Long)
  case InvalidMnemonic(reason: KeyError.MnemonicReason)
  case InvalidWordList(language: Bip39.Language, reason: KeyError.WordListReason)
  case InvalidPassphrase(reason: KeyError.PassphraseReason)
  case InvalidDerivation(reason: KeyError.DerivationReason)
  case InvalidPath(reason: KeyError.PathReason)

  def kind: KeyErrorKind = this match {
    case InvalidEntropy(_)     => KeyErrorKind.InvalidEntropy
    case InvalidMnemonic(_)    => KeyErrorKind.InvalidMnemonic
    case InvalidWordList(_, _) => KeyErrorKind.InvalidWordList
    case InvalidPassphrase(_)  => KeyErrorKind.InvalidPassphrase
    case InvalidDerivation(_)  => KeyErrorKind.InvalidDerivation
    case InvalidPath(_)        => KeyErrorKind.InvalidPath
  }

  def message: String = this match {
    case InvalidEntropy(actual)                                             => s"entropy must be 16..32 bytes in steps of 4, got $actual"
    case InvalidMnemonic(reason)                                            => reason.message
    case InvalidWordList(language, KeyError.WordListReason.MissingResource) => s"missing resource for ${language.name}"
    case InvalidWordList(language, reason)                                  => s"${language.name}: ${reason.message}"
    case InvalidPassphrase(reason)                                          => reason.message
    case InvalidDerivation(reason)                                          => reason.message
    case InvalidPath(reason)                                                => reason.message
  }
}

object KeyError {
  enum MnemonicReason {
    case UnassignedCodePoint, Checksum

    /** The first word not in the list, by position from 0. */
    case UnknownWord(word: Int)
    case WordCount(actual: Int)
    def message: String = this match {
      case UnassignedCodePoint => "the phrase holds a code point Unicode 15.0 does not assign"
      case UnknownWord(word)   => s"word $word is not in the list"
      case Checksum            => "checksum mismatch"
      case WordCount(actual)   => s"expected 12, 15, 18, 21 or 24 words, got $actual"
    }
  }

  enum WordListReason {
    case Count(actual: Int)

    /** The first word holding a code point Unicode 15.0 does not assign, by position from 0. */
    case UnassignedCodePoint(word: Int)
    case InvalidWords, MissingResource
    def message: String = this match {
      case Count(actual)             => s"expected 2048 words, got $actual"
      case UnassignedCodePoint(word) => s"word $word holds a code point Unicode 15.0 does not assign"
      case InvalidWords              => "expected 2048 distinct words without separators"
      case MissingResource           => "missing resource"
    }
  }

  enum PassphraseReason {
    case UnassignedCodePoint

    /** An Icarus passphrase holding a lone surrogate, which has no UTF-8 encoding. */
    case LoneSurrogate
    def message: String = this match {
      case UnassignedCodePoint => "the passphrase holds a code point Unicode 15.0 does not assign"
      case LoneSurrogate       => "the passphrase holds a lone surrogate, which has no UTF-8 encoding"
    }
  }

  enum DerivationReason {
    case IndexOutOfRange(actual: Long)
    case ChainCodeLength(actual: Long)
    case SeedLength(actual: Long)
    case RootSecretLength(actual: Long)
    case HardenedOnly, TweakOutOfRange, PrivateKeyRequired, NonCanonicalPoint

    /**
     * A BIP32 key that is zero (a master's `I[0:32]`, a child's sum) or a public child that is the identity: the scheme's
     * or libsecp256k1's refusal of it, kept as the cause (libsecp256k1's tweak additions fail on nothing else here).
     */
    case ZeroKey(cause: CryptoError)
    case Crypto(cause: CryptoError)
    case PointDecode(cause: Throwable)
    def message: String = this match {
      case IndexOutOfRange(actual)            => s"index $actual out of range"
      case ChainCodeLength(actual)            => s"a chain code is 32 bytes, got $actual"
      case SeedLength(_)                      => "seed must be 16..64 bytes"
      case RootSecretLength(_)                => "root secret must be 96 bytes"
      case HardenedOnly                       => "SLIP-10 Ed25519 supports hardened indices only"
      case TweakOutOfRange                    => "I_L is not below n (skip this index, per BIP32)"
      case PrivateKeyRequired                 => "hardened children need the private key"
      case ZeroKey(_)                         => "derived key is zero or the identity (skip this index, per BIP32)"
      case Crypto(cause)                      => cause.message
      case PointDecode(_) | NonCanonicalPoint => "verifying key is not a canonical point encoding"
    }
  }

  enum PathReason {
    case MissingMaster, TooDeep
    case Malformed(segment: Int)
    case LeadingZero(segment: Int)
    case TooManyDigits(segment: Int, actual: Int)
    case OutOfRange(segment: Int)

    def refusal: PathRefusal = this match {
      case MissingMaster       => PathRefusal.MissingMaster
      case TooDeep             => PathRefusal.TooDeep
      case Malformed(_)        => PathRefusal.Malformed
      case LeadingZero(_)      => PathRefusal.LeadingZero
      case TooManyDigits(_, _) => PathRefusal.TooManyDigits
      case OutOfRange(_)       => PathRefusal.OutOfRange
    }

    def message: String = this match {
      case MissingMaster             => "path must start with m"
      case TooDeep                   => s"path has more than ${ChildIndex.MaxDepth} segments"
      case Malformed(at)             => s"path segment $at is malformed"
      case LeadingZero(at)           => s"path segment $at has a leading zero"
      case TooManyDigits(at, actual) => s"path segment $at has $actual digits, more than ${ChildIndex.MaxSegmentDigits}"
      case OutOfRange(at)            => s"path segment $at is out of range"
    }
  }

  extension (error: InvalidPath) def refusal: PathRefusal = error.reason.refusal

  // ------------------------------------------------------------------ wire views (conformance.md section 6)

  given WireProjection[MnemonicReason, wire.MnemonicReason] = {
    case MnemonicReason.UnassignedCodePoint => wire.MnemonicReason.UnassignedCodePoint
    case MnemonicReason.UnknownWord(word)   => wire.MnemonicReason.UnknownWord(word.toLong)
    case MnemonicReason.Checksum            => wire.MnemonicReason.Checksum
    case MnemonicReason.WordCount(actual)   => wire.MnemonicReason.WordCount(actual.toLong)
  }

  /** The reference reads its own languages' lists, so it never refuses a separator and never names a language. */
  given WireProjection[WordListReason, wire.WordListReason] = {
    case WordListReason.Count(actual)             => wire.WordListReason.Count(actual.toLong)
    case WordListReason.UnassignedCodePoint(word) => wire.WordListReason.UnassignedCodePoint(word.toLong)
    case WordListReason.InvalidWords              => wire.WordListReason.InvalidWords
    case WordListReason.MissingResource           => wire.WordListReason.MissingResource
  }

  given WireProjection[PassphraseReason, wire.PassphraseReason] = {
    case PassphraseReason.UnassignedCodePoint => wire.PassphraseReason.UnassignedCodePoint
    case PassphraseReason.LoneSurrogate       => wire.PassphraseReason.LoneSurrogate
  }

  /** Why a derivation is refused, in the spec's terms: a decoder's refusal stays native, a scheme's is nested whole. */
  given WireProjection[DerivationReason, wire.DerivationReason] = {
    case DerivationReason.IndexOutOfRange(_)       => wire.DerivationReason.IndexRange
    case DerivationReason.ChainCodeLength(actual)  => wire.DerivationReason.ChainCodeLength(actual)
    case DerivationReason.SeedLength(actual)       => wire.DerivationReason.SeedLength(actual)
    case DerivationReason.RootSecretLength(actual) => wire.DerivationReason.RootLength(actual)
    case DerivationReason.HardenedOnly             => wire.DerivationReason.HardenedOnly
    case DerivationReason.TweakOutOfRange          => wire.DerivationReason.TweakRange
    case DerivationReason.PrivateKeyRequired       => wire.DerivationReason.PrivateKeyRequired
    case DerivationReason.NonCanonicalPoint        => wire.DerivationReason.NonCanonicalPoint
    case DerivationReason.PointDecode(_)           => wire.DerivationReason.NonCanonicalPoint
    case DerivationReason.ZeroKey(_)               => wire.DerivationReason.ZeroKey
    case DerivationReason.Crypto(cause)            => wire.DerivationReason.Crypto(CryptoError.view(cause))
  }

  /** The error as the schema writes it: what a vector pins (conformance.md section 2). */
  given WireProjection[KeyError, wire.KeyError] = {
    case InvalidEntropy(actual) => wire.KeyError.InvalidEntropy(Option.when(actual >= 0)(actual))
    case InvalidMnemonic(reason) =>
      wire.KeyError.InvalidMnemonic(WireProjection[MnemonicReason, wire.MnemonicReason].wire(reason))
    case InvalidWordList(_, reason) =>
      wire.KeyError.InvalidWordList(WireProjection[WordListReason, wire.WordListReason].wire(reason), None)
    case InvalidPassphrase(reason) =>
      wire.KeyError.InvalidPassphrase(WireProjection[PassphraseReason, wire.PassphraseReason].wire(reason))
    case InvalidDerivation(reason) =>
      wire.KeyError.InvalidDerivation(WireProjection[DerivationReason, wire.DerivationReason].wire(reason))
    case InvalidPath(reason) =>
      // the refusal is the schema's own type
      val refusal = reason.refusal
      reason match {
        case PathReason.MissingMaster             => wire.KeyError.InvalidPath(refusal, None, None)
        case PathReason.TooDeep                   => wire.KeyError.InvalidPath(refusal, None, None)
        case PathReason.Malformed(at)             => wire.KeyError.InvalidPath(refusal, Some(at.toLong), None)
        case PathReason.LeadingZero(at)           => wire.KeyError.InvalidPath(refusal, Some(at.toLong), None)
        case PathReason.TooManyDigits(at, digits) => wire.KeyError.InvalidPath(refusal, Some(at.toLong), Some(digits.toLong))
        case PathReason.OutOfRange(at)            => wire.KeyError.InvalidPath(refusal, Some(at.toLong), None)
      }
  }

  /** `e`'s wire view. */
  def view(e: KeyError): wire.KeyError = WireProjection[KeyError, wire.KeyError].wire(e)
}
