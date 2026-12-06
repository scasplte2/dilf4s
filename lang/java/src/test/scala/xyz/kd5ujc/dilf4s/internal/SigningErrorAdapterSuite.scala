package xyz.kd5ujc.dilf4s.internal

import java.util.Optional

import xyz.kd5ujc.crypto.keys.{Bip39, KeyError}
import xyz.kd5ujc.crypto.signing.CryptoError.{EncodingReason, KeyReason, Operation, Scheme, Subject}
import xyz.kd5ujc.crypto.signing.{CryptoError, Ecrecover}
import xyz.kd5ujc.dilf4s.error.{CryptoError => JCrypto, KeyError => JKey, PathRefusal => JPath, Preview => JPreview}
import xyz.kd5ujc.models.crypto_errors.{CryptoErrorKind, KeyErrorKind}

import weaver.FunSuite

object SigningErrorAdapterSuite extends FunSuite {
  private val detail = new IllegalArgumentException("backend detail")

  test("all signing cases retain Java record kinds and diagnostics") {
    val cases: Vector[(CryptoError, JCrypto)] = Vector(
      CryptoError.InvalidEncoding(Subject.Signature(Scheme.Secp256k1Ecdsa), EncodingReason.Length(64, 0)) ->
      new JCrypto.InvalidEncoding(
        new JCrypto.Subject.Signature(JCrypto.Scheme.SECP256K1_ECDSA),
        new JCrypto.EncodingReason.Length(64, 0)
      ),
      CryptoError.InvalidKey(KeyReason.ScalarRange(Scheme.P256)) ->
      new JCrypto.InvalidKey(new JCrypto.KeyReason.ScalarRange(JCrypto.Scheme.P256)),
      CryptoError.BackendFailure(Operation.Verify, detail) -> new JCrypto.BackendFailure(JCrypto.Operation.VERIFY, detail)
    )
    expect
      .same(CryptoErrorKind.values.toVector, cases.map(_._1.kind))
      .and(expect.same(cases.map(_._2), cases.map(c => Errors.cryptoError(c._1))))
      .and(expect.same(JCrypto.Kind.values.toVector.filterNot(_ == JCrypto.Kind.TYPE_MISMATCH), cases.map(_._2.kind)))
  }

  test("every encoding subject, scheme and reason is typed in Java, causes kept, and rendered only by what() and message()") {
    val foreign = new IllegalArgumentException("decoder detail")
    val backend = new CryptoError.BackendFailure(Operation.BlsG1Decode, detail)
    val jBackend = new JCrypto.BackendFailure(JCrypto.Operation.BLS_G1_DECODE, detail)
    val subjects: Vector[(Subject, JCrypto.Subject)] =
      Scheme.values.toVector.flatMap { s =>
        val j = Errors.scheme(s)
        Vector(
          Subject.SigningKey(s)   -> (new JCrypto.Subject.SigningKey(j): JCrypto.Subject),
          Subject.VerifyingKey(s) -> new JCrypto.Subject.VerifyingKey(j),
          Subject.Signature(s)    -> new JCrypto.Subject.Signature(j)
        )
      } ++ Vector(
        Subject.Bip340Message             -> JCrypto.Subject.Input.BIP340_MESSAGE,
        Subject.Bip340AuxiliaryRandomness -> JCrypto.Subject.Input.BIP340_AUXILIARY_RANDOMNESS,
        Subject.NonceRandomness           -> JCrypto.Subject.Input.NONCE_RANDOMNESS,
        Subject.RistrettoSeed             -> JCrypto.Subject.Input.RISTRETTO_SEED,
        Subject.BlsAggregate              -> JCrypto.Subject.Input.BLS_AGGREGATE,
        Subject.HashToCurveDst            -> JCrypto.Subject.Input.HASH_TO_CURVE_DST,
        Subject.EcrecoverDigest           -> JCrypto.Subject.Input.ECRECOVER_DIGEST,
        Subject.EcrecoverSignature        -> JCrypto.Subject.Input.ECRECOVER_SIGNATURE
      )
    val reasons: Vector[(EncodingReason, JCrypto.EncodingReason)] = Vector(
      EncodingReason.Length(64, 63)      -> new JCrypto.EncodingReason.Length(64, 63),
      EncodingReason.EcdsaScalarRange    -> new JCrypto.EncodingReason.EcdsaScalarRange(),
      EncodingReason.HighS               -> new JCrypto.EncodingReason.HighS(),
      EncodingReason.RistrettoLength(63) -> new JCrypto.EncodingReason.RistrettoLength(63),
      EncodingReason.RistrettoElement(CryptoError.DecodeFailure.Foreign(foreign)) ->
      new JCrypto.EncodingReason.RistrettoElement(new JCrypto.DecodeFailure.Foreign(foreign)),
      EncodingReason.RistrettoElement(CryptoError.DecodeFailure.Identity) ->
      new JCrypto.EncodingReason.RistrettoElement(new JCrypto.DecodeFailure.Identity()),
      EncodingReason.RistrettoScalar(CryptoError.DecodeFailure.ZeroScalar) ->
      new JCrypto.EncodingReason.RistrettoScalar(new JCrypto.DecodeFailure.ZeroScalar()),
      EncodingReason.RistrettoScalar(CryptoError.DecodeFailure.Backend(backend)) ->
      new JCrypto.EncodingReason.RistrettoScalar(new JCrypto.DecodeFailure.Backend(jBackend)),
      EncodingReason.BlsDecode(backend) -> new JCrypto.EncodingReason.BlsDecode(jBackend),
      EncodingReason.OutsideG2          -> new JCrypto.EncodingReason.OutsideG2(),
      EncodingReason.EmptyAggregate     -> new JCrypto.EncodingReason.EmptyAggregate(),
      EncodingReason.InvalidDst         -> new JCrypto.EncodingReason.InvalidDst(),
      EncodingReason.Recovery(Ecrecover.Error.DigestLength(31)) ->
      new JCrypto.EncodingReason.Recovery(new JCrypto.RecoveryError.DigestLength(31)),
      EncodingReason.Recovery(Ecrecover.Error.SignatureLength(64)) ->
      new JCrypto.EncodingReason.Recovery(new JCrypto.RecoveryError.SignatureLength(64)),
      EncodingReason.Recovery(Ecrecover.Error.InvalidRecoveryId(2)) ->
      new JCrypto.EncodingReason.Recovery(new JCrypto.RecoveryError.InvalidRecoveryId(2)),
      EncodingReason.Recovery(Ecrecover.Error.InvalidPublicKey(Ecrecover.KeyFault.Length(3))) ->
      new JCrypto.EncodingReason.Recovery(new JCrypto.RecoveryError.InvalidPublicKey(new JCrypto.KeyFault.Length(3))),
      EncodingReason.Recovery(Ecrecover.Error.InvalidPublicKey(Ecrecover.KeyFault.Prefix(5, 33))) ->
      new JCrypto.EncodingReason.Recovery(new JCrypto.RecoveryError.InvalidPublicKey(new JCrypto.KeyFault.Prefix(5, 33))),
      EncodingReason.Recovery(Ecrecover.Error.InvalidPublicKey(Ecrecover.KeyFault.NotOnCurve(foreign))) ->
      new JCrypto.EncodingReason.Recovery(new JCrypto.RecoveryError.InvalidPublicKey(new JCrypto.KeyFault.NotOnCurve(foreign)))
    )
    val nestedKept = Vector(
      EncodingReason.RistrettoScalar(CryptoError.DecodeFailure.Backend(backend)),
      EncodingReason.BlsDecode(backend)
    ).map(Errors.encodingReason).map {
      case r: JCrypto.EncodingReason.RistrettoScalar =>
        r.cause match {
          case b: JCrypto.DecodeFailure.Backend => b.cause.cause eq detail
          case _                                => false
        }
      case r: JCrypto.EncodingReason.BlsDecode => r.cause.cause eq detail
      case _                                   => false
    }
    val subject = Subject.Signature(Scheme.Ed25519)
    val retained = Errors.encodingReason(EncodingReason.RistrettoElement(CryptoError.DecodeFailure.Foreign(foreign))) match {
      case r: JCrypto.EncodingReason.RistrettoElement =>
        r.cause match {
          case f: JCrypto.DecodeFailure.Foreign => f.cause eq foreign
          case _                                => false
        }
      case _ => false
    }
    expect
      .same(JCrypto.Scheme.values.toVector.map(_.name), Scheme.values.toVector.map(s => Errors.scheme(s).name))
      .and(
        expect.same(
          Scheme.values.toVector.map(s => (s.label, s.keyLabel)),
          Scheme.values.toVector.map(s => (Errors.scheme(s).label, Errors.scheme(s).keyLabel))
        )
      )
      .and(expect.same(subjects.map(_._2), subjects.map(s => Errors.cryptoSubject(s._1))))
      .and(expect.same(subjects.map(_._1.label), subjects.map(_._2.label)))
      .and(expect.same(reasons.map(_._2), reasons.map(r => Errors.encodingReason(r._1))))
      .and(expect.same(reasons.map(_._1.message), reasons.map(_._2.message)))
      .and(expect(retained, "a foreign decoder exception is the same cause in Java"))
      .and(expect.same(Vector(true, true), nestedKept))
      .and(
        expect.same(
          reasons.map(r => new JCrypto.InvalidEncoding(Errors.cryptoSubject(subject), r._2)),
          reasons.map(r => Errors.cryptoError(CryptoError.InvalidEncoding(subject, r._1)))
        )
      )
  }

  test("every key reason is typed in Java, causes kept, and rendered only by message()") {
    val foreign = new IllegalArgumentException("decoder detail")
    val reasons: Vector[(KeyReason, JCrypto.KeyReason)] =
      Scheme.values.toVector.flatMap { s =>
        val j = Errors.scheme(s)
        Vector(
          KeyReason.ScalarRange(s)     -> (new JCrypto.KeyReason.ScalarRange(j): JCrypto.KeyReason),
          KeyReason.InvalidPoint(s)    -> new JCrypto.KeyReason.InvalidPoint(j),
          KeyReason.CompressedPoint(s) -> new JCrypto.KeyReason.CompressedPoint(j),
          KeyReason.Decode(s, CryptoError.DecodeFailure.Foreign(foreign)) ->
          new JCrypto.KeyReason.Decode(j, new JCrypto.DecodeFailure.Foreign(foreign)),
          KeyReason.ScalarDecode(s, CryptoError.DecodeFailure.ZeroScalar) ->
          new JCrypto.KeyReason.ScalarDecode(j, new JCrypto.DecodeFailure.ZeroScalar())
        )
      } ++ Vector(
        KeyReason.Ed25519Bip32Scalar     -> new JCrypto.KeyReason.Ed25519Bip32Scalar(),
        KeyReason.BlsSubgroup            -> new JCrypto.KeyReason.BlsSubgroup(),
        KeyReason.Eip2333SeedLength(31)  -> new JCrypto.KeyReason.Eip2333SeedLength(31),
        KeyReason.Eip2333Index(1L << 32) -> new JCrypto.KeyReason.Eip2333Index(1L << 32),
        KeyReason.ZeroNonce              -> new JCrypto.KeyReason.ZeroNonce(),
        KeyReason.Recovery(Ecrecover.Error.InvalidPublicKey(Ecrecover.KeyFault.NotOnCurve(foreign))) ->
        new JCrypto.KeyReason.Recovery(new JCrypto.RecoveryError.InvalidPublicKey(new JCrypto.KeyFault.NotOnCurve(foreign)))
      )
    expect
      .same(reasons.map(r => new JCrypto.InvalidKey(r._2)), reasons.map(r => Errors.cryptoError(CryptoError.InvalidKey(r._1))))
      .and(expect.same(reasons.map(_._1.message), reasons.map(_._2.message)))
  }

  test("a backend failure keeps the backend's exception as its cause, maps every operation, and renders only in message()") {
    val bare = new IllegalStateException()
    val all = Operation.values.toVector
    val mapped = all.map(o => Errors.cryptoError(CryptoError.BackendFailure(o, detail)))
    expect
      .same(JCrypto.Operation.values.toVector.map(o => new JCrypto.BackendFailure(o, detail)), mapped)
      .and(expect.same(all.map(_.label), all.map(o => Errors.cryptoOperation(o).label)))
      .and(
        expect(mapped.forall { case b: JCrypto.BackendFailure => b.cause eq detail; case _ => false }, "the cause is the same exception")
      )
      .and(
        expect.same(
          Vector("secp256k1 verify: backend detail", "secp256k1 verify: java.lang.IllegalStateException"),
          Vector(detail, bare).map(c => new JCrypto.BackendFailure(JCrypto.Operation.VERIFY, c).message)
        )
      )
  }

  test("all key cases retain Java record kinds, absent separators and path refusals") {
    val none = java.util.OptionalInt.empty()
    val cases: Vector[(KeyError, JKey)] = Vector(
      KeyError.InvalidEntropy(0)                                 -> new JKey.InvalidEntropy(0),
      KeyError.InvalidMnemonic(KeyError.MnemonicReason.Checksum) -> new JKey.InvalidMnemonic(new JKey.MnemonicReason.Checksum()),
      KeyError.InvalidWordList(Bip39.Language.English, KeyError.WordListReason.Count(0)) ->
      new JKey.InvalidWordList(new JKey.WordListReason.Count(0), Optional.empty[JPreview]()),
      KeyError.InvalidPassphrase(KeyError.PassphraseReason.UnassignedCodePoint) ->
      new JKey.InvalidPassphrase(JKey.PassphraseReason.UNASSIGNED_CODE_POINT),
      KeyError.InvalidDerivation(KeyError.DerivationReason.PrivateKeyRequired) -> new JKey.InvalidDerivation(
        new JKey.DerivationReason.PrivateKeyRequired()
      ),
      KeyError
        .InvalidPath(KeyError.PathReason.LeadingZero(2)) -> new JKey.InvalidPath(JPath.LEADING_ZERO, java.util.OptionalInt.of(2), none)
    )
    expect
      .same(KeyErrorKind.values.toVector, cases.map(_._1.kind))
      .and(expect.same(cases.map(_._2), cases.map(c => Errors.keyError(c._1))))
      .and(expect.same(JKey.Kind.values.toVector.filterNot(_ == JKey.Kind.TYPE_MISMATCH), cases.map(_._2.kind)))
  }

  test("every key reason is typed in Java, a scheme's or a decoder's refusal kept as the cause") {
    val foreign = new IllegalArgumentException("decoder detail")
    val crypto = CryptoError.InvalidKey(KeyReason.ScalarRange(Scheme.Secp256k1Ecdsa))
    val jCrypto = new JCrypto.InvalidKey(new JCrypto.KeyReason.ScalarRange(JCrypto.Scheme.SECP256K1_ECDSA))
    val none = java.util.OptionalInt.empty()
    val at = (n: Int) => java.util.OptionalInt.of(n)
    val cases: Vector[(KeyError, JKey)] = Vector(
      KeyError.InvalidMnemonic(KeyError.MnemonicReason.UnassignedCodePoint) ->
      new JKey.InvalidMnemonic(new JKey.MnemonicReason.UnassignedCodePoint()),
      KeyError.InvalidMnemonic(KeyError.MnemonicReason.WordCount(11))  -> new JKey.InvalidMnemonic(new JKey.MnemonicReason.WordCount(11)),
      KeyError.InvalidMnemonic(KeyError.MnemonicReason.UnknownWord(3)) -> new JKey.InvalidMnemonic(new JKey.MnemonicReason.UnknownWord(3)),
      KeyError.InvalidWordList(Bip39.Language.English, KeyError.WordListReason.UnassignedCodePoint(7)) ->
      new JKey.InvalidWordList(new JKey.WordListReason.UnassignedCodePoint(7), Optional.empty[JPreview]()),
      KeyError.InvalidWordList(Bip39.Language.English, KeyError.WordListReason.InvalidWords) ->
      new JKey.InvalidWordList(new JKey.WordListReason.InvalidWords(), Optional.empty[JPreview]()),
      KeyError.InvalidWordList(Bip39.Language.Japanese, KeyError.WordListReason.MissingResource) ->
      new JKey.InvalidWordList(new JKey.WordListReason.MissingResource(), Optional.empty[JPreview]()),
      KeyError.InvalidDerivation(KeyError.DerivationReason.IndexOutOfRange(1L << 31)) ->
      new JKey.InvalidDerivation(new JKey.DerivationReason.IndexOutOfRange(1L << 31)),
      KeyError.InvalidDerivation(KeyError.DerivationReason.ChainCodeLength(31)) ->
      new JKey.InvalidDerivation(new JKey.DerivationReason.ChainCodeLength(31)),
      KeyError.InvalidDerivation(KeyError.DerivationReason.SeedLength(15)) ->
      new JKey.InvalidDerivation(new JKey.DerivationReason.SeedLength(15)),
      KeyError.InvalidDerivation(KeyError.DerivationReason.RootSecretLength(95)) ->
      new JKey.InvalidDerivation(new JKey.DerivationReason.RootSecretLength(95)),
      KeyError.InvalidDerivation(KeyError.DerivationReason.HardenedOnly) ->
      new JKey.InvalidDerivation(new JKey.DerivationReason.HardenedOnly()),
      KeyError.InvalidDerivation(KeyError.DerivationReason.TweakOutOfRange) ->
      new JKey.InvalidDerivation(new JKey.DerivationReason.TweakOutOfRange()),
      KeyError.InvalidDerivation(KeyError.DerivationReason.NonCanonicalPoint) ->
      new JKey.InvalidDerivation(new JKey.DerivationReason.NonCanonicalPoint()),
      KeyError.InvalidDerivation(KeyError.DerivationReason.ZeroKey(crypto)) ->
      new JKey.InvalidDerivation(new JKey.DerivationReason.ZeroKey(jCrypto)),
      KeyError.InvalidDerivation(KeyError.DerivationReason.Crypto(crypto)) ->
      new JKey.InvalidDerivation(new JKey.DerivationReason.Crypto(jCrypto)),
      KeyError.InvalidDerivation(KeyError.DerivationReason.PointDecode(foreign)) ->
      new JKey.InvalidDerivation(new JKey.DerivationReason.PointDecode(foreign)),
      KeyError.InvalidPath(KeyError.PathReason.MissingMaster)        -> new JKey.InvalidPath(JPath.MISSING_MASTER, none, none),
      KeyError.InvalidPath(KeyError.PathReason.TooDeep)              -> new JKey.InvalidPath(JPath.TOO_DEEP, none, none),
      KeyError.InvalidPath(KeyError.PathReason.Malformed(1))         -> new JKey.InvalidPath(JPath.MALFORMED, at(1), none),
      KeyError.InvalidPath(KeyError.PathReason.TooManyDigits(2, 11)) -> new JKey.InvalidPath(JPath.TOO_MANY_DIGITS, at(2), at(11)),
      KeyError.InvalidPath(KeyError.PathReason.OutOfRange(0))        -> new JKey.InvalidPath(JPath.OUT_OF_RANGE, at(0), none)
    )
    val point = Errors.keyError(KeyError.InvalidDerivation(KeyError.DerivationReason.PointDecode(foreign)))
    expect
      .same(cases.map(_._2), cases.map(c => Errors.keyError(c._1)))
      .and(
        expect(
          point match {
            case d: JKey.InvalidDerivation =>
              d.reason match { case p: JKey.DerivationReason.PointDecode => p.cause eq foreign; case _ => false }
            case _ => false
          },
          "the decoder's exception is the cause, kept whole"
        )
      )
  }
}
