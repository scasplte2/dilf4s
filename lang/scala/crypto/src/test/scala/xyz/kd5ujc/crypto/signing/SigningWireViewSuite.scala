package xyz.kd5ujc.crypto.signing

import xyz.kd5ujc.core.canonical.{Codec, WireProjection}
import xyz.kd5ujc.crypto.keys.{Bip39, KeyError}
import xyz.kd5ujc.crypto.signing.CryptoError.{DecodeFailure, EncodingReason, KeyReason, Operation, Scheme, Subject}
import xyz.kd5ujc.models.{crypto_errors => wire}

import weaver.{Expectations, FunSuite}

/**
 * The reference's signing and key errors projected onto their generated wire views (conformance.md section 6): each
 * native case and the view it gives, a foreign or backend cause staying native; and every view through its codec and
 * back. The projections are exhaustive matches, so a native case added without one does not compile; this suite pins
 * what each one gives.
 */
object SigningWireViewSuite extends FunSuite {
  private val foreign = new IllegalArgumentException("decoder detail")
  private val backend = new CryptoError.BackendFailure(Operation.BlsG2Decode, foreign)

  /** Each view encodes, and decodes back to itself. */
  private def roundTrips[W](codec: Codec[W], views: Vector[W]): Expectations =
    views.foldLeft(success)((acc, v) => acc.and(expect.same(Right(Right(v)), codec.canonical.canonical(v).map(codec.decoder.decode))))

  test("every scheme, subject and backend operation projects onto the schema's names, one by one") {
    val schemes = Scheme.values.toVector.map(WireProjection[Scheme, wire.SigningScheme].wire)
    val operations = Operation.values.toVector.map(WireProjection[Operation, wire.CryptoBackendOperation].wire)
    val subjects: Vector[(Subject, wire.CryptoSubject)] =
      Scheme.values.toVector.zip(schemes).flatMap {
        case (s, w) =>
          Vector(
            Subject.SigningKey(s)   -> wire.CryptoSubject.SigningKey(w),
            Subject.VerifyingKey(s) -> wire.CryptoSubject.VerifyingKey(w),
            Subject.Signature(s)    -> wire.CryptoSubject.Signature(w)
          )
      } ++ Vector(
        Subject.Bip340Message             -> wire.CryptoSubject.Bip340Message,
        Subject.Bip340AuxiliaryRandomness -> wire.CryptoSubject.Bip340AuxiliaryRandomness,
        Subject.NonceRandomness           -> wire.CryptoSubject.NonceRandomness,
        Subject.RistrettoSeed             -> wire.CryptoSubject.RistrettoSeed,
        Subject.BlsAggregate              -> wire.CryptoSubject.BlsAggregate,
        Subject.HashToCurveDst            -> wire.CryptoSubject.HashToCurveDst,
        Subject.EcrecoverDigest           -> wire.CryptoSubject.EcrecoverDigest,
        Subject.EcrecoverSignature        -> wire.CryptoSubject.EcrecoverSignature
      )
    expect
      .same(
        Vector(
          "Ed25519",
          "Ed25519-BIP32",
          "secp256k1-ECDSA",
          "BIP-340",
          "secp256k1-tagged-Schnorr",
          "P-256-ECDSA",
          "ristretto255-Schnorr",
          "BLS12-381-PoP"
        ),
        schemes.map(_.wire)
      )
      .and(expect.same(wire.SigningScheme.values.toSet, schemes.toSet))
      // each of the reference's calls, in its order; the Rust SDK's HKDF is the schema's rest
      .and(
        expect.same(
          Vector(
            "secp256k1SecKeyVerify",
            "secp256k1PubkeyParse",
            "secp256k1Verify",
            "secp256k1PrivKeyTweakAdd",
            "secp256k1PubKeyTweakAdd",
            "secp256k1SignSchnorr",
            "secp256k1VerifySchnorr",
            "blsSecretKey",
            "blsG1Decode",
            "blsG2Decode",
            "blsPublicKey",
            "blsSign",
            "blsVerify",
            "blsAggregate",
            "blsPairing",
            "blsHashToCurve",
            "blsMasterKey",
            "blsChildKey",
            "ecdsaSign"
          ),
          operations.map(_.wire)
        )
      )
      // every subject: each scheme's three, and the eight other inputs
      .and(expect.same(3 * Scheme.values.length + 8, subjects.size))
      .and(expect.same(subjects.map(_._2), subjects.map(s => WireProjection[Subject, wire.CryptoSubject].wire(s._1))))
  }

  test("each encoding and key reason gives its view, a decoder's or backend's own refusal staying native") {
    val p256 = wire.SigningScheme.P256Ecdsa
    val ristretto = wire.SigningScheme.Ristretto255Schnorr
    val recovery = Ecrecover.Error.InvalidRecoveryId(2)
    val encoding: Vector[(EncodingReason, wire.CryptoEncodingReason)] = Vector(
      EncodingReason.Length(64, 63)                                   -> wire.CryptoEncodingReason.Width(64, 63),
      EncodingReason.EcdsaScalarRange                                 -> wire.CryptoEncodingReason.ScalarRange,
      EncodingReason.HighS                                            -> wire.CryptoEncodingReason.HighS,
      EncodingReason.RistrettoLength(63)                              -> wire.CryptoEncodingReason.Width(64, 63),
      EncodingReason.RistrettoElement(DecodeFailure.Foreign(foreign)) -> wire.CryptoEncodingReason.NotAPoint,
      EncodingReason.RistrettoElement(DecodeFailure.Identity)         -> wire.CryptoEncodingReason.Identity,
      EncodingReason.RistrettoScalar(DecodeFailure.Foreign(foreign))  -> wire.CryptoEncodingReason.ScalarRange,
      EncodingReason.BlsDecode(backend)                               -> wire.CryptoEncodingReason.NotInGroup,
      EncodingReason.OutsideG2                                        -> wire.CryptoEncodingReason.NotInGroup,
      EncodingReason.EmptyAggregate                                   -> wire.CryptoEncodingReason.EmptyAggregate,
      EncodingReason.InvalidDst                                       -> wire.CryptoEncodingReason.InvalidDst,
      EncodingReason.Recovery(recovery) -> wire.CryptoEncodingReason.Recovery(wire.EcrecoverError.InvalidRecoveryId(2))
    )
    val key: Vector[(KeyReason, wire.CryptoKeyReason)] = Vector(
      KeyReason.ScalarRange(Scheme.P256)                                    -> wire.CryptoKeyReason.ScalarRange(p256),
      KeyReason.InvalidPoint(Scheme.P256)                                   -> wire.CryptoKeyReason.NotAPoint(p256),
      KeyReason.CompressedPoint(Scheme.P256)                                -> wire.CryptoKeyReason.NotCompressed(p256),
      KeyReason.Decode(Scheme.Ristretto255, DecodeFailure.Foreign(foreign)) -> wire.CryptoKeyReason.NotAPoint(ristretto),
      KeyReason.Decode(Scheme.Ristretto255, DecodeFailure.Identity)         -> wire.CryptoKeyReason.Identity(ristretto),
      KeyReason.Decode(Scheme.Bls, DecodeFailure.Backend(backend)) -> wire.CryptoKeyReason.NotInGroup(wire.SigningScheme.Bls12381Pop),
      KeyReason.Decode(Scheme.Bls, DecodeFailure.Identity)         -> wire.CryptoKeyReason.Identity(wire.SigningScheme.Bls12381Pop),
      KeyReason.InvalidPoint(Scheme.Bls)                           -> wire.CryptoKeyReason.NotInGroup(wire.SigningScheme.Bls12381Pop),
      KeyReason.ScalarDecode(Scheme.Ristretto255, DecodeFailure.ZeroScalar) -> wire.CryptoKeyReason.ScalarRange(ristretto),
      KeyReason.Ed25519Bip32Scalar                                          -> wire.CryptoKeyReason.Ed25519Bip32Scalar,
      KeyReason.BlsSubgroup            -> wire.CryptoKeyReason.NotInGroup(wire.SigningScheme.Bls12381Pop),
      KeyReason.Eip2333SeedLength(31)  -> wire.CryptoKeyReason.Eip2333SeedLength(31),
      KeyReason.Eip2333Index(1L << 32) -> wire.CryptoKeyReason.Eip2333Index,
      KeyReason.ZeroNonce              -> wire.CryptoKeyReason.ZeroNonce,
      KeyReason.Recovery(Ecrecover.Error.InvalidPublicKey(Ecrecover.KeyFault.NotOnCurve(foreign))) ->
      wire.CryptoKeyReason.Recovery(wire.EcrecoverError.InvalidPublicKey(wire.EcrecoverKeyFault.NotOnCurve))
    )
    val errors: Vector[(CryptoError, wire.CryptoError)] = Vector(
      CryptoError.InvalidEncoding(Subject.Signature(Scheme.P256), EncodingReason.HighS) ->
      wire.CryptoError.InvalidEncoding(wire.CryptoSubject.Signature(p256), wire.CryptoEncodingReason.HighS),
      CryptoError.InvalidKey(KeyReason.BlsSubgroup) ->
      wire.CryptoError.InvalidKey(wire.CryptoKeyReason.NotInGroup(wire.SigningScheme.Bls12381Pop)),
      backend -> wire.CryptoError.BackendFailure(wire.CryptoBackendOperation.BlsG2Decode)
    )
    expect
      .same(encoding.map(_._2), encoding.map(e => WireProjection[EncodingReason, wire.CryptoEncodingReason].wire(e._1)))
      .and(expect.same(key.map(_._2), key.map(k => WireProjection[KeyReason, wire.CryptoKeyReason].wire(k._1))))
      .and(expect.same(errors.map(_._2), errors.map(e => CryptoError.view(e._1))))
      .and(roundTrips(wire.CryptoError.codec, errors.map(_._2) ++ key.map(k => wire.CryptoError.InvalidKey(k._2))))
  }

  test("ecrecover's refusals project onto ecrecover-error, the decoder's cause staying native") {
    val cases: Vector[(Ecrecover.Error, wire.EcrecoverError)] = Vector(
      Ecrecover.Error.DigestLength(31)     -> wire.EcrecoverError.DigestLength(31),
      Ecrecover.Error.SignatureLength(64)  -> wire.EcrecoverError.SignatureLength(64),
      Ecrecover.Error.InvalidRecoveryId(2) -> wire.EcrecoverError.InvalidRecoveryId(2),
      Ecrecover.Error.InvalidPublicKey(Ecrecover.KeyFault.Length(0)) -> wire.EcrecoverError.InvalidPublicKey(
        wire.EcrecoverKeyFault.Length(0)
      ),
      Ecrecover.Error.InvalidPublicKey(Ecrecover.KeyFault.Prefix(5, 33)) ->
      wire.EcrecoverError.InvalidPublicKey(wire.EcrecoverKeyFault.Prefix(5, 33)),
      Ecrecover.Error.InvalidPublicKey(Ecrecover.KeyFault.NotOnCurve(foreign)) ->
      wire.EcrecoverError.InvalidPublicKey(wire.EcrecoverKeyFault.NotOnCurve)
    )
    expect
      .same(cases.map(_._2), cases.map(c => Ecrecover.Error.view(c._1)))
      .and(roundTrips(wire.EcrecoverError.codec, cases.map(_._2)))
      .and(
        expect.same(
          Vector[wire.CryptoError](
            wire.CryptoError.InvalidEncoding(
              wire.CryptoSubject.EcrecoverDigest,
              wire.CryptoEncodingReason.Recovery(wire.EcrecoverError.DigestLength(31))
            ),
            wire.CryptoError
              .InvalidKey(wire.CryptoKeyReason.Recovery(wire.EcrecoverError.InvalidPublicKey(wire.EcrecoverKeyFault.Length(0))))
          ),
          Vector(Ecrecover.Error.DigestLength(31), Ecrecover.Error.InvalidPublicKey(Ecrecover.KeyFault.Length(0)))
            .map(e => CryptoError.view(e.toCryptoError))
        )
      )
  }

  test("each key error gives its view: positions and sizes, a scheme's refusal nested, a decoder's staying native") {
    val crypto = CryptoError.InvalidKey(KeyReason.Ed25519Bip32Scalar)
    val nested = wire.CryptoError.InvalidKey(wire.CryptoKeyReason.Ed25519Bip32Scalar)
    val derivation = (r: wire.DerivationReason) => wire.KeyError.InvalidDerivation(r)
    val cases: Vector[(KeyError, wire.KeyError)] = Vector(
      KeyError.InvalidEntropy(15)  -> wire.KeyError.InvalidEntropy(Some(15L)),
      KeyError.InvalidEntropy(-16) -> wire.KeyError.InvalidEntropy(None),
      KeyError.InvalidMnemonic(KeyError.MnemonicReason.UnassignedCodePoint) -> wire.KeyError.InvalidMnemonic(
        wire.MnemonicReason.UnassignedCodePoint
      ),
      KeyError.InvalidMnemonic(KeyError.MnemonicReason.WordCount(11))  -> wire.KeyError.InvalidMnemonic(wire.MnemonicReason.WordCount(11)),
      KeyError.InvalidMnemonic(KeyError.MnemonicReason.UnknownWord(3)) -> wire.KeyError.InvalidMnemonic(wire.MnemonicReason.UnknownWord(3)),
      KeyError.InvalidMnemonic(KeyError.MnemonicReason.Checksum)       -> wire.KeyError.InvalidMnemonic(wire.MnemonicReason.Checksum),
      KeyError.InvalidWordList(Bip39.Language.Czech, KeyError.WordListReason.Count(2)) ->
      wire.KeyError.InvalidWordList(wire.WordListReason.Count(2), None),
      KeyError.InvalidWordList(Bip39.Language.English, KeyError.WordListReason.UnassignedCodePoint(7)) ->
      wire.KeyError.InvalidWordList(wire.WordListReason.UnassignedCodePoint(7), None),
      KeyError.InvalidWordList(Bip39.Language.English, KeyError.WordListReason.InvalidWords) ->
      wire.KeyError.InvalidWordList(wire.WordListReason.InvalidWords, None),
      KeyError.InvalidWordList(Bip39.Language.Korean, KeyError.WordListReason.MissingResource) ->
      wire.KeyError.InvalidWordList(wire.WordListReason.MissingResource, None),
      KeyError.InvalidPassphrase(KeyError.PassphraseReason.UnassignedCodePoint) ->
      wire.KeyError.InvalidPassphrase(wire.PassphraseReason.UnassignedCodePoint),
      KeyError.InvalidDerivation(KeyError.DerivationReason.IndexOutOfRange(1L << 31)) -> derivation(wire.DerivationReason.IndexRange),
      KeyError.InvalidDerivation(KeyError.DerivationReason.ChainCodeLength(31))  -> derivation(wire.DerivationReason.ChainCodeLength(31)),
      KeyError.InvalidDerivation(KeyError.DerivationReason.SeedLength(65))       -> derivation(wire.DerivationReason.SeedLength(65)),
      KeyError.InvalidDerivation(KeyError.DerivationReason.RootSecretLength(95)) -> derivation(wire.DerivationReason.RootLength(95)),
      KeyError.InvalidDerivation(KeyError.DerivationReason.HardenedOnly)         -> derivation(wire.DerivationReason.HardenedOnly),
      KeyError.InvalidDerivation(KeyError.DerivationReason.TweakOutOfRange)      -> derivation(wire.DerivationReason.TweakRange),
      KeyError.InvalidDerivation(KeyError.DerivationReason.PrivateKeyRequired)   -> derivation(wire.DerivationReason.PrivateKeyRequired),
      KeyError.InvalidDerivation(KeyError.DerivationReason.NonCanonicalPoint)    -> derivation(wire.DerivationReason.NonCanonicalPoint),
      KeyError.InvalidDerivation(KeyError.DerivationReason.PointDecode(foreign)) -> derivation(wire.DerivationReason.NonCanonicalPoint),
      KeyError.InvalidDerivation(KeyError.DerivationReason.ZeroKey(crypto))      -> derivation(wire.DerivationReason.ZeroKey),
      KeyError.InvalidDerivation(KeyError.DerivationReason.Crypto(crypto))       -> derivation(wire.DerivationReason.Crypto(nested)),
      KeyError.InvalidPath(KeyError.PathReason.MissingMaster)  -> wire.KeyError.InvalidPath(wire.PathRefusal.MissingMaster, None, None),
      KeyError.InvalidPath(KeyError.PathReason.Malformed(1))   -> wire.KeyError.InvalidPath(wire.PathRefusal.Malformed, Some(1L), None),
      KeyError.InvalidPath(KeyError.PathReason.LeadingZero(0)) -> wire.KeyError.InvalidPath(wire.PathRefusal.LeadingZero, Some(0L), None),
      KeyError.InvalidPath(KeyError.PathReason.TooManyDigits(2, 11)) ->
      wire.KeyError.InvalidPath(wire.PathRefusal.TooManyDigits, Some(2L), Some(11L)),
      KeyError.InvalidPath(KeyError.PathReason.OutOfRange(0)) -> wire.KeyError.InvalidPath(wire.PathRefusal.OutOfRange, Some(0L), None),
      KeyError.InvalidPath(KeyError.PathReason.TooDeep)       -> wire.KeyError.InvalidPath(wire.PathRefusal.TooDeep, None, None)
    )
    expect
      .same(cases.map(_._2), cases.map(c => KeyError.view(c._1)))
      .and(roundTrips(wire.KeyError.codec, cases.map(_._2)))
  }
}
