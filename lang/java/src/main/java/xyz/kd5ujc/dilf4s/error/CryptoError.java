package xyz.kd5ujc.dilf4s.error;

/** A signing key, verifying key or signature its scheme does not accept ({@code crypto-errors.cddl}), or a null argument ({@link TypeMismatch}). */
public sealed interface CryptoError
  permits
    CryptoError.InvalidEncoding,
    CryptoError.InvalidKey,
    CryptoError.BackendFailure,
    CryptoError.TypeMismatch {

  /**
   * The kind.
   *
   * @return the kind, whose {@link Kind#wire()} is the name the schema and the vectors give it
   */
  Kind kind();

  /**
   * {@code InvalidEncoding}: bytes the scheme does not accept as {@code subject}, by a typed reason.
   *
   * @param subject what the bytes were read as
   * @param reason why they were refused
   */
  record InvalidEncoding(Subject subject, EncodingReason reason) implements CryptoError {
    @Override
    public Kind kind() {
      return Kind.INVALID_ENCODING;
    }

    /**
     * What the refused bytes are, for presentation.
     *
     * @return the subject's label
     */
    public String what() {
      return subject.label();
    }

    /**
     * Why they were refused, for presentation.
     *
     * @return the message
     */
    public String message() {
      return reason.message();
    }
  }

  /**
   * {@code InvalidKey}: a key its scheme does not accept, by a typed reason.
   *
   * @param reason why the key was refused
   */
  record InvalidKey(KeyReason reason) implements CryptoError {
    @Override
    public Kind kind() {
      return Kind.INVALID_KEY;
    }

    /**
     * Why the key was refused, for presentation.
     *
     * @return the message
     */
    public String message() {
      return reason.message();
    }
  }

  /**
   * {@code BackendFailure}: a native backend call that failed, with the exception it raised kept as the cause.
   *
   * @param operation the backend call
   * @param cause what the backend raised
   */
  record BackendFailure(Operation operation, Throwable cause) implements CryptoError {
    @Override
    public Kind kind() {
      return Kind.BACKEND_FAILURE;
    }

    /**
     * The failure, for presentation: the operation and the cause's message (or its class, when it has none).
     *
     * @return the message
     */
    public String message() {
      String detail = cause.getMessage();
      return operation.label() + ": " + (detail == null ? cause.getClass().getName() : detail);
    }
  }

  /** A native backend call. */
  enum Operation {
    /** {@code secp256k1 secKeyVerify}. */
    SEC_KEY_VERIFY("secp256k1 secKeyVerify"),
    /** {@code secp256k1 pubkeyParse}. */
    PUBKEY_PARSE("secp256k1 pubkeyParse"),
    /** {@code secp256k1 verify}. */
    VERIFY("secp256k1 verify"),
    /** {@code secp256k1 privKeyTweakAdd}. */
    PRIV_KEY_TWEAK_ADD("secp256k1 privKeyTweakAdd"),
    /** {@code secp256k1 pubKeyTweakAdd}. */
    PUB_KEY_TWEAK_ADD("secp256k1 pubKeyTweakAdd"),
    /** {@code secp256k1 signSchnorr}. */
    SIGN_SCHNORR("secp256k1 signSchnorr"),
    /** {@code secp256k1 verifySchnorr}. */
    VERIFY_SCHNORR("secp256k1 verifySchnorr"),
    /** {@code blst from_bendian}. */
    BLS_SECRET("blst from_bendian"),
    /** {@code blst P1_Affine}. */
    BLS_G1_DECODE("blst P1_Affine"),
    /** {@code blst P2_Affine}. */
    BLS_G2_DECODE("blst P2_Affine"),
    /** {@code blst P1}. */
    BLS_PUBLIC_KEY("blst P1"),
    /** {@code blst sign}. */
    BLS_SIGN("blst sign"),
    /** {@code blst core_verify}. */
    BLS_VERIFY("blst core_verify"),
    /** {@code blst aggregate}. */
    BLS_AGGREGATE("blst aggregate"),
    /** {@code blst pairing}. */
    BLS_PAIRING("blst pairing"),
    /** {@code blst hash_to}. */
    BLS_HASH_TO_CURVE("blst hash_to"),
    /** {@code blst derive_master_eip2333}. */
    BLS_MASTER("blst derive_master_eip2333"),
    /** {@code blst derive_child_eip2333}. */
    BLS_CHILD("blst derive_child_eip2333"),
    /** An ECDSA signer's call: libsecp256k1's for secp256k1, BouncyCastle's for P-256. */
    ECDSA_SIGN("ECDSA sign");

    private final String label;

    Operation(String label) {
      this.label = label;
    }

    /**
     * Its name, for presentation.
     *
     * @return the label
     */
    public String label() {
      return label;
    }
  }

  /** A signature scheme. */
  enum Scheme {
    /** Ed25519. */
    ED25519("Ed25519", "Ed25519"),
    /** Ed25519-BIP32. */
    ED25519_BIP32("Ed25519-BIP32", "Ed25519-BIP32"),
    /** ECDSA on secp256k1. */
    SECP256K1_ECDSA("secp256k1-ECDSA", "secp256k1"),
    /** BIP-340 Schnorr. */
    BIP340("BIP-340", "BIP-340"),
    /** Tagged Schnorr on secp256k1. */
    TAGGED_SCHNORR("secp256k1-tagged-Schnorr", "secp256k1-tagged-Schnorr"),
    /** ECDSA on P-256. */
    P256("P-256-ECDSA", "P-256"),
    /** Schnorr on ristretto255. */
    RISTRETTO255("ristretto255-Schnorr", "ristretto255"),
    /** BLS12-381 with proof of possession. */
    BLS("BLS12-381-PoP", "BLS");

    private final String label;
    private final String keyLabel;

    Scheme(String label, String keyLabel) {
      this.label = label;
      this.keyLabel = keyLabel;
    }

    /**
     * The scheme's name, for presentation.
     *
     * @return the label
     */
    public String label() {
      return label;
    }

    /**
     * The name its keys are given, for presentation.
     *
     * @return the key label
     */
    public String keyLabel() {
      return keyLabel;
    }
  }

  /** What refused bytes were read as. */
  sealed interface Subject permits Subject.SigningKey, Subject.VerifyingKey, Subject.Signature, Subject.Input {

    /**
     * Its name, for presentation.
     *
     * @return the label
     */
    String label();

    /** A scheme's signing key. */
    record SigningKey(Scheme scheme) implements Subject {
      @Override
      public String label() {
        return scheme == Scheme.SECP256K1_ECDSA ? "secp256k1-ECDSA signing key" : scheme.keyLabel() + " signing key";
      }
    }

    /** A scheme's verifying key. */
    record VerifyingKey(Scheme scheme) implements Subject {
      @Override
      public String label() {
        return scheme == Scheme.BLS ? "BLS public key" : scheme.keyLabel() + " verifying key";
      }
    }

    /** A scheme's signature. */
    record Signature(Scheme scheme) implements Subject {
      @Override
      public String label() {
        return scheme.keyLabel() + " signature";
      }
    }

    /** Another input of a signing operation. */
    enum Input implements Subject {
      /** A BIP-340 message. */
      BIP340_MESSAGE("BIP-340 message"),
      /** BIP-340 auxiliary randomness. */
      BIP340_AUXILIARY_RANDOMNESS("BIP-340 auxiliary randomness"),
      /** Nonce randomness. */
      NONCE_RANDOMNESS("nonce randomness"),
      /** A ristretto255 seed. */
      RISTRETTO_SEED("ristretto255 seed"),
      /** A BLS aggregate. */
      BLS_AGGREGATE("BLS aggregate"),
      /** A hash-to-curve domain separation tag. */
      HASH_TO_CURVE_DST("hash-to-curve DST"),
      /** An ecrecover digest. */
      ECRECOVER_DIGEST("ecrecover digest"),
      /** An ecrecover signature. */
      ECRECOVER_SIGNATURE("ecrecover signature");

      private final String label;

      Input(String label) {
        this.label = label;
      }

      @Override
      public String label() {
        return label;
      }
    }
  }

  /** Why a point or scalar did not decode, with the decoder's own refusal kept as the cause. */
  sealed interface DecodeFailure permits DecodeFailure.Foreign, DecodeFailure.Backend, DecodeFailure.Identity, DecodeFailure.ZeroScalar {

    /** The decoding library refused, with what it raised. */
    record Foreign(Throwable cause) implements DecodeFailure {}

    /** A native backend call failed. */
    record Backend(BackendFailure cause) implements DecodeFailure {}

    /** The identity element, which is not accepted. */
    record Identity() implements DecodeFailure {}

    /** The zero scalar, which is not accepted. */
    record ZeroScalar() implements DecodeFailure {}
  }

  /** Why a secp256k1 public key given to ecrecover is not one. */
  sealed interface KeyFault permits KeyFault.Length, KeyFault.Prefix, KeyFault.NotOnCurve {

    /** Neither 33 nor 65 bytes. */
    record Length(long actual) implements KeyFault {}

    /** A first byte that is not the tag of the form of that length. */
    record Prefix(int actual, long length) implements KeyFault {}

    /** A well-formed encoding of no point of the curve, with the decoder's refusal. */
    record NotOnCurve(Throwable cause) implements KeyFault {}
  }

  /** Why ecrecover refused its input. */
  sealed interface RecoveryError
    permits RecoveryError.DigestLength, RecoveryError.SignatureLength, RecoveryError.InvalidRecoveryId, RecoveryError.InvalidPublicKey {

    /**
     * The refusal, for presentation.
     *
     * @return the message
     */
    String message();

    /** A digest that is not 32 bytes. */
    record DigestLength(long actual) implements RecoveryError {
      @Override
      public String message() {
        return "the digest is 32 bytes, got " + actual;
      }
    }

    /** A signature that is not 65 bytes. */
    record SignatureLength(long actual) implements RecoveryError {
      @Override
      public String message() {
        return "a signature is 65 bytes (r \u2016 s \u2016 v), got " + actual;
      }
    }

    /** A recovery ID other than 27, 28, 0 or 1. */
    record InvalidRecoveryId(int actual) implements RecoveryError {
      @Override
      public String message() {
        return "v is 27 or 28 (or 0 or 1), got " + actual;
      }
    }

    /** Not a secp256k1 public key. */
    record InvalidPublicKey(KeyFault fault) implements RecoveryError {
      @Override
      public String message() {
        return "not a secp256k1 public key";
      }
    }
  }

  /** Why bytes do not encode their subject. */
  sealed interface EncodingReason
    permits
      EncodingReason.Length,
      EncodingReason.EcdsaScalarRange,
      EncodingReason.HighS,
      EncodingReason.RistrettoLength,
      EncodingReason.RistrettoElement,
      EncodingReason.RistrettoScalar,
      EncodingReason.BlsDecode,
      EncodingReason.OutsideG2,
      EncodingReason.EmptyAggregate,
      EncodingReason.InvalidDst,
      EncodingReason.Recovery {

    /**
     * The refusal, for presentation.
     *
     * @return the message
     */
    String message();

    /** The wrong length: {@code expected} and {@code actual} bytes. */
    record Length(long expected, long actual) implements EncodingReason {
      @Override
      public String message() {
        return "expected " + expected + " bytes, got " + actual;
      }
    }

    /** An ECDSA signature whose r or s is outside [1, n). */
    record EcdsaScalarRange() implements EncodingReason {
      @Override
      public String message() {
        return "r and s must be in [1, n)";
      }
    }

    /** An ECDSA signature whose s is above n/2 (only low-S is valid). */
    record HighS() implements EncodingReason {
      @Override
      public String message() {
        return "s must be low (s <= n/2)";
      }
    }

    /** A ristretto255 signature of the wrong length. */
    record RistrettoLength(long actual) implements EncodingReason {
      @Override
      public String message() {
        return RISTRETTO;
      }
    }

    /** A ristretto255 signature whose R does not decode. */
    record RistrettoElement(DecodeFailure cause) implements EncodingReason {
      @Override
      public String message() {
        return RISTRETTO;
      }
    }

    /** A ristretto255 signature whose z does not decode. */
    record RistrettoScalar(DecodeFailure cause) implements EncodingReason {
      @Override
      public String message() {
        return RISTRETTO;
      }
    }

    /** A BLS point the backend does not decode. */
    record BlsDecode(BackendFailure cause) implements EncodingReason {
      @Override
      public String message() {
        return "does not decode";
      }
    }

    /** A BLS signature outside G2. */
    record OutsideG2() implements EncodingReason {
      @Override
      public String message() {
        return "outside G2";
      }
    }

    /** An aggregate of no signatures. */
    record EmptyAggregate() implements EncodingReason {
      @Override
      public String message() {
        return "at least one signature is required";
      }
    }

    /** A hash-to-curve domain separation tag outside its grammar. */
    record InvalidDst() implements EncodingReason {
      @Override
      public String message() {
        return "must be 1..255 printable ASCII characters";
      }
    }

    /** An ecrecover input refused. */
    record Recovery(RecoveryError cause) implements EncodingReason {
      @Override
      public String message() {
        return cause.message();
      }
    }

    /** The shape of a ristretto255 signature, for presentation. */
    String RISTRETTO = "expected R (non-identity element) || z (canonical scalar)";
  }

  /** Why a key is not one its scheme accepts. */
  sealed interface KeyReason
    permits
      KeyReason.ScalarRange,
      KeyReason.InvalidPoint,
      KeyReason.CompressedPoint,
      KeyReason.Decode,
      KeyReason.ScalarDecode,
      KeyReason.Ed25519Bip32Scalar,
      KeyReason.BlsSubgroup,
      KeyReason.Eip2333SeedLength,
      KeyReason.Eip2333Index,
      KeyReason.ZeroNonce,
      KeyReason.Recovery {

    /**
     * The refusal, for presentation.
     *
     * @return the message
     */
    String message();

    /** A secret scalar outside the scheme's range. */
    record ScalarRange(Scheme scheme) implements KeyReason {
      @Override
      public String message() {
        return switch (scheme) {
          case BLS -> "BLS secret key must be a scalar in [1, r)";
          case RISTRETTO255 -> "ristretto255 secret key must be a canonical non-zero scalar";
          default -> scheme.keyLabel() + " secret key must be a scalar in [1, n)";
        };
      }
    }

    /** A verifying key that is not a valid point. */
    record InvalidPoint(Scheme scheme) implements KeyReason {
      @Override
      public String message() {
        return scheme.keyLabel() + " verifying key is not a valid point";
      }
    }

    /** A verifying key that is not a compressed point. */
    record CompressedPoint(Scheme scheme) implements KeyReason {
      @Override
      public String message() {
        return scheme.keyLabel() + " verifying key is not a compressed point";
      }
    }

    /** A verifying key that does not decode, or decodes to the identity ({@link DecodeFailure.Identity}). */
    record Decode(Scheme scheme, DecodeFailure cause) implements KeyReason {
      @Override
      public String message() {
        if (cause instanceof DecodeFailure.Identity) {
          return scheme.keyLabel() + " verifying key is the identity";
        }
        return switch (scheme) {
          case RISTRETTO255 -> "ristretto255 verifying key is not a canonical element";
          case BLS -> "BLS public key does not decode";
          default -> scheme.keyLabel() + " verifying key is not a valid point";
        };
      }
    }

    /** A secret scalar that does not decode, with the decoder's refusal. */
    record ScalarDecode(Scheme scheme, DecodeFailure cause) implements KeyReason {
      @Override
      public String message() {
        return scheme == Scheme.RISTRETTO255
          ? "ristretto255 secret key must be a canonical non-zero scalar"
          : scheme.keyLabel() + " secret key must be a scalar in [1, n)";
      }
    }

    /** An Ed25519-BIP32 kL that is not a multiple of 8 below 2^255. */
    record Ed25519Bip32Scalar() implements KeyReason {
      @Override
      public String message() {
        return "kL must be a multiple of 8 below 2^255";
      }
    }

    /** A BLS public key outside G1's order-r subgroup (its identity is {@link Decode} with {@link DecodeFailure.Identity}). */
    record BlsSubgroup() implements KeyReason {
      @Override
      public String message() {
        return "BLS public key is outside G1";
      }
    }

    /** An EIP-2333 seed shorter than 32 bytes. */
    record Eip2333SeedLength(long actual) implements KeyReason {
      @Override
      public String message() {
        return "EIP-2333 seeds are at least 32 bytes";
      }
    }

    /** An EIP-2333 index wider than 32 bits. */
    record Eip2333Index(long actual) implements KeyReason {
      @Override
      public String message() {
        return "EIP-2333 indices are 32-bit";
      }
    }

    /**
     * A signature whose nonce, reduced mod the group order, is zero (Ed25519, Ed25519-BIP32 and KES leaves,
     * ristretto255): its signature would give the secret key away, so none is made. No input is known to reach it.
     */
    record ZeroNonce() implements KeyReason {
      @Override
      public String message() {
        return "the nonce is zero: its signature would give the secret key away";
      }
    }

    /** An ecrecover public key refused. */
    record Recovery(RecoveryError cause) implements KeyReason {
      @Override
      public String message() {
        return cause.message();
      }
    }
  }

  /**
   * {@code TypeMismatch}: a null argument, or a null element or component of one: the schema's {@code ArgumentType}
   * (its wire form is {@code canonical-error}'s {@code TypeMismatch} holding it, as each SDK refuses an argument not
   * of its host type).
   *
   * @param reason the argument's host type and position, and the null element's index
   */
  record TypeMismatch(SchemaReason.ArgumentType reason) implements CryptoError {
    @Override
    public Kind kind() {
      return Kind.TYPE_MISMATCH;
    }
  }

  /** The kinds of {@code CryptoError}, in the order the schema lists them. */
  enum Kind {
    /** {@code InvalidEncoding}. */
    INVALID_ENCODING("InvalidEncoding"),
    /** {@code InvalidKey}. */
    INVALID_KEY("InvalidKey"),
    /** {@code BackendFailure}. */
    BACKEND_FAILURE("BackendFailure"),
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
