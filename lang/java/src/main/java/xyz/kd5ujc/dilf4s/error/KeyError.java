package xyz.kd5ujc.dilf4s.error;

import java.util.Optional;
import java.util.OptionalInt;

/**
 * A key derivation the reference refuses ({@code key-error}, {@code crypto-errors.cddl}), by a typed reason, or a null
 * argument ({@link TypeMismatch}).
 */
public sealed interface KeyError
  permits
    KeyError.InvalidEntropy,
    KeyError.InvalidMnemonic,
    KeyError.InvalidWordList,
    KeyError.InvalidPassphrase,
    KeyError.InvalidDerivation,
    KeyError.InvalidPath,
    KeyError.TypeMismatch {

  /**
   * The kind.
   *
   * @return the kind, whose {@link Kind#wire()} is the name the schema and the vectors give it
   */
  Kind kind();

  /**
   * {@code InvalidEntropy}: BIP-39 entropy that is not 16, 20, 24, 28 or 32 bytes.
   *
   * @param actual its length in bytes
   */
  record InvalidEntropy(long actual) implements KeyError {
    @Override
    public Kind kind() {
      return Kind.INVALID_ENTROPY;
    }
  }

  /**
   * {@code InvalidMnemonic}: a BIP-39 phrase refused.
   *
   * @param reason why
   */
  record InvalidMnemonic(MnemonicReason reason) implements KeyError {
    @Override
    public Kind kind() {
      return Kind.INVALID_MNEMONIC;
    }
  }

  /**
   * {@code InvalidWordList}: a BIP-39 word list refused. The reference reads only its own languages' lists, so it never
   * refuses a separator, and {@code separator} is empty.
   *
   * @param reason why
   * @param separator a one-character phrase separator that parsing does not split on, previewed
   */
  record InvalidWordList(WordListReason reason, Optional<Preview> separator) implements KeyError {
    @Override
    public Kind kind() {
      return Kind.INVALID_WORD_LIST;
    }
  }

  /**
   * {@code InvalidPassphrase}: a BIP-39 passphrase holding a code point Unicode 15.0 does not assign, or an Icarus one
   * holding a lone surrogate.
   *
   * @param reason why
   */
  record InvalidPassphrase(PassphraseReason reason) implements KeyError {
    @Override
    public Kind kind() {
      return Kind.INVALID_PASSPHRASE;
    }
  }

  /**
   * {@code InvalidDerivation}: an HD derivation refused.
   *
   * @param reason why, with a scheme's or a decoder's refusal kept as the cause
   */
  record InvalidDerivation(DerivationReason reason) implements KeyError {
    @Override
    public Kind kind() {
      return Kind.INVALID_DERIVATION;
    }
  }

  /**
   * {@code InvalidPath}: a derivation path refused, by the first rule it breaks.
   *
   * @param refusal the rule
   * @param segment the segment that breaks it, by position (0 is the first after {@code m}); empty for {@code
   *     missingMaster} and {@code tooDeep}
   * @param digits the segment's number of digits, for {@code tooManyDigits} only
   */
  record InvalidPath(PathRefusal refusal, OptionalInt segment, OptionalInt digits) implements KeyError {
    @Override
    public Kind kind() {
      return Kind.INVALID_PATH;
    }
  }

  /**
   * {@code TypeMismatch}: a null argument, or a null element or component of one: the schema's {@code ArgumentType}
   * (its wire form is {@code canonical-error}'s {@code TypeMismatch} holding it, as each SDK refuses an argument not
   * of its host type).
   *
   * @param reason the argument's host type and position, and the null element's index
   */
  record TypeMismatch(SchemaReason.ArgumentType reason) implements KeyError {
    @Override
    public Kind kind() {
      return Kind.TYPE_MISMATCH;
    }
  }

  /** Why a BIP-39 phrase is refused, checked in this order. */
  sealed interface MnemonicReason
    permits MnemonicReason.UnassignedCodePoint, MnemonicReason.WordCount, MnemonicReason.UnknownWord, MnemonicReason.Checksum {

    /** A code point Unicode 15.0 does not assign, a noncharacter or a lone surrogate. */
    record UnassignedCodePoint() implements MnemonicReason {}

    /**
     * Not 12, 15, 18, 21 or 24 words.
     *
     * @param actual the number of words
     */
    record WordCount(int actual) implements MnemonicReason {}

    /**
     * A word not in the list.
     *
     * @param word the first such word's position, from 0
     */
    record UnknownWord(int word) implements MnemonicReason {}

    /** A checksum that does not match the entropy. */
    record Checksum() implements MnemonicReason {}
  }

  /** Why a word list is refused, checked in this order. */
  sealed interface WordListReason
    permits WordListReason.Count, WordListReason.UnassignedCodePoint, WordListReason.InvalidWords, WordListReason.MissingResource {

    /**
     * Not 2048 words.
     *
     * @param actual the number of words
     */
    record Count(int actual) implements WordListReason {}

    /**
     * A word holding a code point Unicode 15.0 does not assign, a noncharacter or a lone surrogate.
     *
     * @param word the first such word's position, from 0
     */
    record UnassignedCodePoint(int word) implements WordListReason {}

    /** Normalised words that are not 2048 distinct, non-empty words free of separators. */
    record InvalidWords() implements WordListReason {}

    /** A bundled list whose resource is missing. */
    record MissingResource() implements WordListReason {}
  }

  /** Why a passphrase is refused. */
  enum PassphraseReason {
    /** {@code unassignedCodePoint}: a code point Unicode 15.0 does not assign, a noncharacter or a lone surrogate. */
    UNASSIGNED_CODE_POINT("unassignedCodePoint"),
    /** {@code loneSurrogate}: an Icarus passphrase holding a lone surrogate, which has no UTF-8 encoding. */
    LONE_SURROGATE("loneSurrogate");

    private final String wire;

    PassphraseReason(String wire) {
      this.wire = wire;
    }

    /**
     * Its name in the schema: for presentation and the wire, never to branch on.
     *
     * @return the wire name
     */
    public String wire() {
      return wire;
    }
  }

  /** Why an HD derivation is refused, with what a scheme or a decoder refused kept as the cause. */
  sealed interface DerivationReason
    permits
      DerivationReason.IndexOutOfRange,
      DerivationReason.ChainCodeLength,
      DerivationReason.SeedLength,
      DerivationReason.RootSecretLength,
      DerivationReason.HardenedOnly,
      DerivationReason.TweakOutOfRange,
      DerivationReason.PrivateKeyRequired,
      DerivationReason.NonCanonicalPoint,
      DerivationReason.ZeroKey,
      DerivationReason.Crypto,
      DerivationReason.PointDecode {

    /**
     * A child index of 2^31 or more.
     *
     * @param actual the index
     */
    record IndexOutOfRange(long actual) implements DerivationReason {}

    /**
     * A chain code that is not 32 bytes.
     *
     * @param actual its length in bytes
     */
    record ChainCodeLength(long actual) implements DerivationReason {}

    /**
     * A SLIP-10 or BIP32 seed that is not 16 to 64 bytes.
     *
     * @param actual its length in bytes
     */
    record SeedLength(long actual) implements DerivationReason {}

    /**
     * An Icarus root that is not 96 bytes.
     *
     * @param actual its length in bytes
     */
    record RootSecretLength(long actual) implements DerivationReason {}

    /** A soft index for SLIP-10 Ed25519, which derives hardened children only. */
    record HardenedOnly() implements DerivationReason {}

    /** A BIP32 index whose {@code I[0:32]} is not below n: the caller moves to the next index. */
    record TweakOutOfRange() implements DerivationReason {}

    /** A hardened index for public derivation, which needs the private key. */
    record PrivateKeyRequired() implements DerivationReason {}

    /** An Icarus verifying key that is not a canonical point encoding. */
    record NonCanonicalPoint() implements DerivationReason {}

    /**
     * A BIP32 key that is zero, or a public child that is the identity: the caller moves to the next index.
     *
     * @param cause the scheme's or the backend's refusal of it
     */
    record ZeroKey(CryptoError cause) implements DerivationReason {}

    /**
     * A derived key its scheme refuses, or a backend call that failed.
     *
     * @param cause the refusal
     */
    record Crypto(CryptoError cause) implements DerivationReason {}

    /**
     * An Icarus verifying key that does not decode, with the decoder's refusal (the schema's {@code
     * NonCanonicalPoint}).
     *
     * @param cause what the decoder raised
     */
    record PointDecode(Throwable cause) implements DerivationReason {}
  }

  /** The kinds of {@code KeyError}, in the order the schema lists them. */
  enum Kind {
    /** {@code InvalidEntropy}. */
    INVALID_ENTROPY("InvalidEntropy"),
    /** {@code InvalidMnemonic}. */
    INVALID_MNEMONIC("InvalidMnemonic"),
    /** {@code InvalidWordList}. */
    INVALID_WORD_LIST("InvalidWordList"),
    /** {@code InvalidPassphrase}. */
    INVALID_PASSPHRASE("InvalidPassphrase"),
    /** {@code InvalidDerivation}. */
    INVALID_DERIVATION("InvalidDerivation"),
    /** {@code InvalidPath}. */
    INVALID_PATH("InvalidPath"),
    /** {@code TypeMismatch}: a null argument ({@link SchemaReason.ArgumentType}). */
    TYPE_MISMATCH("TypeMismatch");

    private final String wire;

    Kind(String wire) {
      this.wire = wire;
    }

    /**
     * The kind's name as the schema and the vectors write it: for presentation and the wire, never to branch on.
     *
     * @return the wire name
     */
    public String wire() {
      return wire;
    }
  }
}
