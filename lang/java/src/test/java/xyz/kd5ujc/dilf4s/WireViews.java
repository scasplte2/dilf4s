package xyz.kd5ujc.dilf4s;

import java.util.LinkedHashMap;
import java.util.Map;

import xyz.kd5ujc.dilf4s.error.CryptoError;
import xyz.kd5ujc.dilf4s.error.KeyError;

/**
 * The binding's signing and key errors as a vector row holds them (conformance.md sections 2 and 6): the schema's wire
 * view, the reference's projection ({@code CryptoError.view}, {@code KeyError.view}) written once more over the Java
 * records, so a row's whole error can be compared with the binding's. Each switch is exhaustive over a sealed type, so a
 * record added to the binding does not compile until it projects. A null argument ({@code TypeMismatch}, no kind of
 * these families' schema) projects as each SDK's refusal of an argument not of its host type is written
 * ({@link ErrorWire#argumentMismatch}), which no row holds.
 */
final class WireViews {
  private WireViews() {}

  private static Value.Map family(String kind, Object... fields) {
    final Map<String, Value> m = new LinkedHashMap<>();
    m.put("kind", V.textValue(kind));
    for (int i = 0; i < fields.length; i += 2) {
      m.put((String) fields[i], (Value) fields[i + 1]);
    }
    return V.ok(Value.map(m), kind);
  }

  private static Value text(String s) {
    return V.textValue(s);
  }

  private static Value integer(long n) {
    return Value.integer(n);
  }

  private static Value scheme(CryptoError.Scheme s) {
    // a scheme's label is its name in the schema and the vectors
    return text(s.label());
  }

  static Value.Map subject(CryptoError.Subject s) {
    return switch (s) {
      case CryptoError.Subject.SigningKey k -> family("SigningKey", "scheme", scheme(k.scheme()));
      case CryptoError.Subject.VerifyingKey k -> family("VerifyingKey", "scheme", scheme(k.scheme()));
      case CryptoError.Subject.Signature k -> family("Signature", "scheme", scheme(k.scheme()));
      case CryptoError.Subject.Input i -> switch (i) {
        case BIP340_MESSAGE -> family("Bip340Message");
        case BIP340_AUXILIARY_RANDOMNESS -> family("Bip340AuxiliaryRandomness");
        case NONCE_RANDOMNESS -> family("NonceRandomness");
        case RISTRETTO_SEED -> family("RistrettoSeed");
        case BLS_AGGREGATE -> family("BlsAggregate");
        case HASH_TO_CURVE_DST -> family("HashToCurveDst");
        case ECRECOVER_DIGEST -> family("EcrecoverDigest");
        case ECRECOVER_SIGNATURE -> family("EcrecoverSignature");
      };
    };
  }

  static Value.Map recovery(CryptoError.RecoveryError e) {
    return switch (e) {
      case CryptoError.RecoveryError.DigestLength x -> family("DigestLength", "actual", integer(x.actual()));
      case CryptoError.RecoveryError.SignatureLength x -> family("SignatureLength", "actual", integer(x.actual()));
      case CryptoError.RecoveryError.InvalidRecoveryId x -> family("InvalidRecoveryId", "actual", integer(x.actual()));
      case CryptoError.RecoveryError.InvalidPublicKey x -> family("InvalidPublicKey", "fault", switch (x.fault()) {
        case CryptoError.KeyFault.Length f -> family("Length", "actual", integer(f.actual()));
        case CryptoError.KeyFault.Prefix f -> family("Prefix", "actual", integer(f.actual()), "length", integer(f.length()));
        case CryptoError.KeyFault.NotOnCurve f -> family("NotOnCurve");
      });
    };
  }

  static Value.Map encodingReason(CryptoError.EncodingReason r) {
    return switch (r) {
      case CryptoError.EncodingReason.Length x -> family("Width", "expected", integer(x.expected()), "actual", integer(x.actual()));
      case CryptoError.EncodingReason.EcdsaScalarRange x -> family("ScalarRange");
      case CryptoError.EncodingReason.HighS x -> family("HighS");
      case CryptoError.EncodingReason.RistrettoLength x -> family("Width", "expected", integer(64), "actual", integer(x.actual()));
      case CryptoError.EncodingReason.RistrettoElement x -> identity(x.cause()) ? family("Identity") : family("NotAPoint");
      case CryptoError.EncodingReason.RistrettoScalar x -> family("ScalarRange");
      // a BLS signature's subgroup is checked while it decodes: one coarse reason
      case CryptoError.EncodingReason.BlsDecode x -> family("NotInGroup");
      case CryptoError.EncodingReason.OutsideG2 x -> family("NotInGroup");
      case CryptoError.EncodingReason.EmptyAggregate x -> family("EmptyAggregate");
      case CryptoError.EncodingReason.InvalidDst x -> family("InvalidDst");
      case CryptoError.EncodingReason.Recovery x -> family("Recovery", "error", recovery(x.cause()));
    };
  }

  /** Whether a decoder refused the identity: every other decode failure is a non-point. */
  private static boolean identity(CryptoError.DecodeFailure f) {
    return switch (f) {
      case CryptoError.DecodeFailure.Identity x -> true;
      case CryptoError.DecodeFailure.Foreign x -> false;
      case CryptoError.DecodeFailure.Backend x -> false;
      case CryptoError.DecodeFailure.ZeroScalar x -> false;
    };
  }

  /** A verifying key that is no point; for BLS, one coarse reason with a point outside G1's subgroup. */
  private static Value.Map notAPoint(CryptoError.Scheme s) {
    return switch (s) {
      case BLS -> family("NotInGroup", "scheme", scheme(s));
      case ED25519, ED25519_BIP32, SECP256K1_ECDSA, BIP340, TAGGED_SCHNORR, P256, RISTRETTO255 -> family("NotAPoint", "scheme", scheme(s));
    };
  }

  static Value.Map keyReason(CryptoError.KeyReason r) {
    return switch (r) {
      case CryptoError.KeyReason.ScalarRange x -> family("ScalarRange", "scheme", scheme(x.scheme()));
      case CryptoError.KeyReason.InvalidPoint x -> notAPoint(x.scheme());
      case CryptoError.KeyReason.CompressedPoint x -> family("NotCompressed", "scheme", scheme(x.scheme()));
      case CryptoError.KeyReason.Decode x -> identity(x.cause()) ? family("Identity", "scheme", scheme(x.scheme())) : notAPoint(x.scheme());
      case CryptoError.KeyReason.ScalarDecode x -> family("ScalarRange", "scheme", scheme(x.scheme()));
      case CryptoError.KeyReason.Ed25519Bip32Scalar x -> family("Ed25519Bip32Scalar");
      case CryptoError.KeyReason.BlsSubgroup x -> notAPoint(CryptoError.Scheme.BLS);
      case CryptoError.KeyReason.Eip2333SeedLength x -> family("Eip2333SeedLength", "actual", integer(x.actual()));
      case CryptoError.KeyReason.Eip2333Index x -> family("Eip2333Index");
      case CryptoError.KeyReason.ZeroNonce x -> family("ZeroNonce");
      case CryptoError.KeyReason.Recovery x -> family("Recovery", "error", recovery(x.cause()));
    };
  }

  private static String operation(CryptoError.Operation o) {
    return switch (o) {
      case SEC_KEY_VERIFY -> "secp256k1SecKeyVerify";
      case PUBKEY_PARSE -> "secp256k1PubkeyParse";
      case VERIFY -> "secp256k1Verify";
      case PRIV_KEY_TWEAK_ADD -> "secp256k1PrivKeyTweakAdd";
      case PUB_KEY_TWEAK_ADD -> "secp256k1PubKeyTweakAdd";
      case SIGN_SCHNORR -> "secp256k1SignSchnorr";
      case VERIFY_SCHNORR -> "secp256k1VerifySchnorr";
      case BLS_SECRET -> "blsSecretKey";
      case BLS_G1_DECODE -> "blsG1Decode";
      case BLS_G2_DECODE -> "blsG2Decode";
      case BLS_PUBLIC_KEY -> "blsPublicKey";
      case BLS_SIGN -> "blsSign";
      case BLS_VERIFY -> "blsVerify";
      case BLS_AGGREGATE -> "blsAggregate";
      case BLS_PAIRING -> "blsPairing";
      case BLS_HASH_TO_CURVE -> "blsHashToCurve";
      case BLS_MASTER -> "blsMasterKey";
      case BLS_CHILD -> "blsChildKey";
      case ECDSA_SIGN -> "ecdsaSign";
    };
  }

  /** A crypto error's wire view. */
  static Value.Map of(CryptoError e) {
    return switch (e) {
      case CryptoError.InvalidEncoding x -> family("InvalidEncoding", "subject", subject(x.subject()), "reason", encodingReason(x.reason()));
      case CryptoError.InvalidKey x -> family("InvalidKey", "reason", keyReason(x.reason()));
      case CryptoError.BackendFailure x -> family("BackendFailure", "operation", text(operation(x.operation())));
      case CryptoError.TypeMismatch x -> ErrorWire.argumentMismatch(x.reason());
    };
  }

  private static Value.Map mnemonic(KeyError.MnemonicReason r) {
    return switch (r) {
      case KeyError.MnemonicReason.UnassignedCodePoint x -> family("UnassignedCodePoint");
      case KeyError.MnemonicReason.WordCount x -> family("WordCount", "actual", integer(x.actual()));
      case KeyError.MnemonicReason.UnknownWord x -> family("UnknownWord", "word", integer(x.word()));
      case KeyError.MnemonicReason.Checksum x -> family("Checksum");
    };
  }

  private static Value.Map wordList(KeyError.WordListReason r) {
    return switch (r) {
      case KeyError.WordListReason.Count x -> family("Count", "actual", integer(x.actual()));
      case KeyError.WordListReason.UnassignedCodePoint x -> family("UnassignedCodePoint", "word", integer(x.word()));
      case KeyError.WordListReason.InvalidWords x -> family("InvalidWords");
      case KeyError.WordListReason.MissingResource x -> family("MissingResource");
    };
  }

  private static Value.Map derivation(KeyError.DerivationReason r) {
    return switch (r) {
      case KeyError.DerivationReason.IndexOutOfRange x -> family("IndexRange");
      case KeyError.DerivationReason.ChainCodeLength x -> family("ChainCodeLength", "actual", integer(x.actual()));
      case KeyError.DerivationReason.SeedLength x -> family("SeedLength", "actual", integer(x.actual()));
      case KeyError.DerivationReason.RootSecretLength x -> family("RootLength", "actual", integer(x.actual()));
      case KeyError.DerivationReason.HardenedOnly x -> family("HardenedOnly");
      case KeyError.DerivationReason.TweakOutOfRange x -> family("TweakRange");
      case KeyError.DerivationReason.PrivateKeyRequired x -> family("PrivateKeyRequired");
      case KeyError.DerivationReason.NonCanonicalPoint x -> family("NonCanonicalPoint");
      case KeyError.DerivationReason.PointDecode x -> family("NonCanonicalPoint");
      case KeyError.DerivationReason.ZeroKey x -> family("ZeroKey");
      case KeyError.DerivationReason.Crypto x -> family("Crypto", "error", of(x.cause()));
    };
  }

  /** A key error's wire view. */
  static Value.Map of(KeyError e) {
    return switch (e) {
      case KeyError.InvalidEntropy x -> family("InvalidEntropy", "actual", integer(x.actual()));
      case KeyError.InvalidMnemonic x -> family("InvalidMnemonic", "reason", mnemonic(x.reason()));
      case KeyError.InvalidWordList x -> x.separator()
        .map(p -> family("InvalidWordList", "reason", wordList(x.reason()), "separator", preview(p)))
        .orElseGet(() -> family("InvalidWordList", "reason", wordList(x.reason())));
      case KeyError.InvalidPassphrase x -> family("InvalidPassphrase", "reason", text(x.reason().wire()));
      case KeyError.InvalidDerivation x -> family("InvalidDerivation", "reason", derivation(x.reason()));
      case KeyError.InvalidPath x -> {
        // an absent optional field is left out
        final Map<String, Value> m = new LinkedHashMap<>();
        m.put("kind", text("InvalidPath"));
        m.put("refusal", text(x.refusal().wire()));
        x.segment().ifPresent(n -> m.put("segment", integer(n)));
        x.digits().ifPresent(n -> m.put("digits", integer(n)));
        yield V.ok(Value.map(m), "InvalidPath");
      }
      case KeyError.TypeMismatch x -> ErrorWire.argumentMismatch(x.reason());
    };
  }

  /** A preview as the schema holds it: its head and length. */
  private static Value.Map preview(xyz.kd5ujc.dilf4s.error.Preview p) {
    final Map<String, Value> m = new LinkedHashMap<>();
    m.put("head", text(p.head()));
    m.put("length", integer(p.length()));
    return V.ok(Value.map(m), "preview");
  }
}
