package xyz.kd5ujc.dilf4s.internal

import xyz.kd5ujc.crypto.signing.{CryptoError => SC}
import xyz.kd5ujc.dilf4s.error.{CryptoError => JC}
import xyz.kd5ujc.jlvm.wire

/**
 * The reference's error families as the Java API's: one exhaustive match per family, so a kind added to a schema is
 * a compile error here until the Java family has it. Pure and total.
 */
object Errors {

  def preview(p: xyz.kd5ujc.core.canonical.Preview): xyz.kd5ujc.dilf4s.error.Preview =
    new xyz.kd5ujc.dilf4s.error.Preview(p.head, p.length, p.truncated)

  def jsonSyntaxReason(r: xyz.kd5ujc.models.codec_errors.JsonSyntaxReason): xyz.kd5ujc.dilf4s.error.JsonSyntaxReason =
    r match {
      case xyz.kd5ujc.models.codec_errors.JsonSyntaxReason.ExpectedValue => xyz.kd5ujc.dilf4s.error.JsonSyntaxReason.EXPECTED_VALUE
      case xyz.kd5ujc.models.codec_errors.JsonSyntaxReason.ExpectedMemberName =>
        xyz.kd5ujc.dilf4s.error.JsonSyntaxReason.EXPECTED_MEMBER_NAME
      case xyz.kd5ujc.models.codec_errors.JsonSyntaxReason.ExpectedColon => xyz.kd5ujc.dilf4s.error.JsonSyntaxReason.EXPECTED_COLON
      case xyz.kd5ujc.models.codec_errors.JsonSyntaxReason.ExpectedCommaOrBracket =>
        xyz.kd5ujc.dilf4s.error.JsonSyntaxReason.EXPECTED_COMMA_OR_BRACKET
      case xyz.kd5ujc.models.codec_errors.JsonSyntaxReason.ExpectedCommaOrBrace =>
        xyz.kd5ujc.dilf4s.error.JsonSyntaxReason.EXPECTED_COMMA_OR_BRACE
      case xyz.kd5ujc.models.codec_errors.JsonSyntaxReason.TrailingContent => xyz.kd5ujc.dilf4s.error.JsonSyntaxReason.TRAILING_CONTENT
      case xyz.kd5ujc.models.codec_errors.JsonSyntaxReason.UnterminatedString =>
        xyz.kd5ujc.dilf4s.error.JsonSyntaxReason.UNTERMINATED_STRING
      case xyz.kd5ujc.models.codec_errors.JsonSyntaxReason.ControlCharacter => xyz.kd5ujc.dilf4s.error.JsonSyntaxReason.CONTROL_CHARACTER
      case xyz.kd5ujc.models.codec_errors.JsonSyntaxReason.InvalidEscape    => xyz.kd5ujc.dilf4s.error.JsonSyntaxReason.INVALID_ESCAPE
    }

  def nonCanonicalReason(r: xyz.kd5ujc.models.codec_errors.NonCanonicalReason): xyz.kd5ujc.dilf4s.error.NonCanonicalReason =
    r match {
      case xyz.kd5ujc.models.codec_errors.NonCanonicalReason.NonShortestArgument =>
        xyz.kd5ujc.dilf4s.error.NonCanonicalReason.NON_SHORTEST_ARGUMENT
      case xyz.kd5ujc.models.codec_errors.NonCanonicalReason.KeyOrder     => xyz.kd5ujc.dilf4s.error.NonCanonicalReason.KEY_ORDER
      case xyz.kd5ujc.models.codec_errors.NonCanonicalReason.NullMapValue => xyz.kd5ujc.dilf4s.error.NonCanonicalReason.NULL_MAP_VALUE
      case xyz.kd5ujc.models.codec_errors.NonCanonicalReason.BignumLeadingZero =>
        xyz.kd5ujc.dilf4s.error.NonCanonicalReason.BIGNUM_LEADING_ZERO
      case xyz.kd5ujc.models.codec_errors.NonCanonicalReason.BignumInRange   => xyz.kd5ujc.dilf4s.error.NonCanonicalReason.BIGNUM_IN_RANGE
      case xyz.kd5ujc.models.codec_errors.NonCanonicalReason.BignumNotBytes  => xyz.kd5ujc.dilf4s.error.NonCanonicalReason.BIGNUM_NOT_BYTES
      case xyz.kd5ujc.models.codec_errors.NonCanonicalReason.RationalNotPair => xyz.kd5ujc.dilf4s.error.NonCanonicalReason.RATIONAL_NOT_PAIR
      case xyz.kd5ujc.models.codec_errors.NonCanonicalReason.RationalNotInteger =>
        xyz.kd5ujc.dilf4s.error.NonCanonicalReason.RATIONAL_NOT_INTEGER
      case xyz.kd5ujc.models.codec_errors.NonCanonicalReason.RationalDenominator =>
        xyz.kd5ujc.dilf4s.error.NonCanonicalReason.RATIONAL_DENOMINATOR
      case xyz.kd5ujc.models.codec_errors.NonCanonicalReason.RationalNotReduced =>
        xyz.kd5ujc.dilf4s.error.NonCanonicalReason.RATIONAL_NOT_REDUCED
    }

  def notJson(r: xyz.kd5ujc.models.codec_errors.NotJson): xyz.kd5ujc.dilf4s.error.NotJson =
    r match {
      case xyz.kd5ujc.models.codec_errors.NotJson.Bytes                  => xyz.kd5ujc.dilf4s.error.NotJson.BYTES
      case xyz.kd5ujc.models.codec_errors.NotJson.NonTerminatingRational => xyz.kd5ujc.dilf4s.error.NotJson.NON_TERMINATING_RATIONAL
      case xyz.kd5ujc.models.codec_errors.NotJson.OverLongNumber         => xyz.kd5ujc.dilf4s.error.NotJson.OVER_LONG_NUMBER
    }

  def expansionRefusal(r: xyz.kd5ujc.models.hash_errors.ExpansionRefusal): xyz.kd5ujc.dilf4s.error.ExpansionRefusal =
    r match {
      case xyz.kd5ujc.models.hash_errors.ExpansionRefusal.EmptyDst     => xyz.kd5ujc.dilf4s.error.ExpansionRefusal.EMPTY_DST
      case xyz.kd5ujc.models.hash_errors.ExpansionRefusal.OutputLength => xyz.kd5ujc.dilf4s.error.ExpansionRefusal.OUTPUT_LENGTH
    }

  def pathRefusal(r: xyz.kd5ujc.models.crypto_errors.PathRefusal): xyz.kd5ujc.dilf4s.error.PathRefusal =
    r match {
      case xyz.kd5ujc.models.crypto_errors.PathRefusal.MissingMaster => xyz.kd5ujc.dilf4s.error.PathRefusal.MISSING_MASTER
      case xyz.kd5ujc.models.crypto_errors.PathRefusal.Malformed     => xyz.kd5ujc.dilf4s.error.PathRefusal.MALFORMED
      case xyz.kd5ujc.models.crypto_errors.PathRefusal.LeadingZero   => xyz.kd5ujc.dilf4s.error.PathRefusal.LEADING_ZERO
      case xyz.kd5ujc.models.crypto_errors.PathRefusal.TooManyDigits => xyz.kd5ujc.dilf4s.error.PathRefusal.TOO_MANY_DIGITS
      case xyz.kd5ujc.models.crypto_errors.PathRefusal.OutOfRange    => xyz.kd5ujc.dilf4s.error.PathRefusal.OUT_OF_RANGE
      case xyz.kd5ujc.models.crypto_errors.PathRefusal.TooDeep       => xyz.kd5ujc.dilf4s.error.PathRefusal.TOO_DEEP
    }

  def rootComponent(r: xyz.kd5ujc.models.proofs_errors.VtRootComponent): xyz.kd5ujc.dilf4s.error.RootComponent =
    r match {
      case xyz.kd5ujc.models.proofs_errors.VtRootComponent.Root    => xyz.kd5ujc.dilf4s.error.RootComponent.ROOT
      case xyz.kd5ujc.models.proofs_errors.VtRootComponent.State   => xyz.kd5ujc.dilf4s.error.RootComponent.STATE
      case xyz.kd5ujc.models.proofs_errors.VtRootComponent.History => xyz.kd5ujc.dilf4s.error.RootComponent.HISTORY
      case xyz.kd5ujc.models.proofs_errors.VtRootComponent.Parent  => xyz.kd5ujc.dilf4s.error.RootComponent.PARENT
    }

  def canonicalError(e: xyz.kd5ujc.core.canonical.CanonicalError): xyz.kd5ujc.dilf4s.error.CanonicalError =
    e match {
      case xyz.kd5ujc.core.canonical.CanonicalError.UnpairedSurrogate => new xyz.kd5ujc.dilf4s.error.CanonicalError.UnpairedSurrogate()
      case xyz.kd5ujc.core.canonical.CanonicalError.DuplicateKey(key) =>
        new xyz.kd5ujc.dilf4s.error.CanonicalError.DuplicateKey(preview(key))
      case xyz.kd5ujc.core.canonical.CanonicalError.RationalTooWide(limit) =>
        new xyz.kd5ujc.dilf4s.error.CanonicalError.RationalTooWide(limit)
      case xyz.kd5ujc.core.canonical.CanonicalError.IntegerTooWide(limit) =>
        new xyz.kd5ujc.dilf4s.error.CanonicalError.IntegerTooWide(limit)
      case xyz.kd5ujc.core.canonical.CanonicalError.JsonSyntax(offset, reason) =>
        new xyz.kd5ujc.dilf4s.error.CanonicalError.JsonSyntax(offset, jsonSyntaxReason(reason))
      case xyz.kd5ujc.core.canonical.CanonicalError.InvalidNumber(length, offset, bound) =>
        new xyz.kd5ujc.dilf4s.error.CanonicalError.InvalidNumber(
          length.fold(java.util.OptionalLong.empty())(java.util.OptionalLong.of),
          offset.fold(java.util.OptionalLong.empty())(java.util.OptionalLong.of),
          bound.fold(java.util.Optional.empty[xyz.kd5ujc.dilf4s.error.NumberBound]())(x => java.util.Optional.of(numberBound(x)))
        )
      case xyz.kd5ujc.core.canonical.CanonicalError.NotJsonRepresentable(what) =>
        new xyz.kd5ujc.dilf4s.error.CanonicalError.NotJsonRepresentable(notJson(what))
      case xyz.kd5ujc.core.canonical.CanonicalError.TypeMismatch(reason) =>
        new xyz.kd5ujc.dilf4s.error.CanonicalError.TypeMismatch(
          new xyz.kd5ujc.dilf4s.error.CanonicalError.Mismatch.Schema(schemaReason(reason))
        )
      case xyz.kd5ujc.core.canonical.CanonicalError.UnexpectedEnd(offset) =>
        new xyz.kd5ujc.dilf4s.error.CanonicalError.UnexpectedEnd(offset)
      case xyz.kd5ujc.core.canonical.CanonicalError.TrailingBytes(offset) =>
        new xyz.kd5ujc.dilf4s.error.CanonicalError.TrailingBytes(offset)
      case xyz.kd5ujc.core.canonical.CanonicalError.DepthExceeded(limit) =>
        new xyz.kd5ujc.dilf4s.error.CanonicalError.DepthExceeded(limit)
      case xyz.kd5ujc.core.canonical.CanonicalError.NonCanonical(offset, reason) =>
        new xyz.kd5ujc.dilf4s.error.CanonicalError.NonCanonical(offset, nonCanonicalReason(reason))
      case xyz.kd5ujc.core.canonical.CanonicalError.Unsupported(offset, item) =>
        new xyz.kd5ujc.dilf4s.error.CanonicalError.Unsupported(offset, unsupportedItem(item))
      case xyz.kd5ujc.core.canonical.CanonicalError.InvalidUtf8(offset) =>
        new xyz.kd5ujc.dilf4s.error.CanonicalError.InvalidUtf8(offset)
    }

  def schemaReason(r: xyz.kd5ujc.core.canonical.SchemaReason): xyz.kd5ujc.dilf4s.error.SchemaReason =
    r match {
      case xyz.kd5ujc.core.canonical.SchemaReason.ScaleBound(actual, maximum) =>
        new xyz.kd5ujc.dilf4s.error.SchemaReason.ScaleBound(actual, maximum)
      case xyz.kd5ujc.core.canonical.SchemaReason.JsonDecoderRefusal(reason, path) =>
        new xyz.kd5ujc.dilf4s.error.SchemaReason.JsonDecoderRefusal(
          jsonDecoderReason(reason),
          path.fold(java.util.Optional.empty[xyz.kd5ujc.dilf4s.error.SchemaReason.JsonDecoderPath]())(p =>
            java.util.Optional.of(jsonDecoderPath(p))
          )
        )
      case xyz.kd5ujc.core.canonical.SchemaReason.IntegerRange(actualBits, minimum, maximum) =>
        new xyz.kd5ujc.dilf4s.error.SchemaReason.IntegerRange(actualBits, integerBound(minimum), integerBound(maximum))
      case xyz.kd5ujc.core.canonical.SchemaReason.ByteSize(actual, minimum, maximum) =>
        new xyz.kd5ujc.dilf4s.error.SchemaReason.ByteSize(
          actual,
          minimum,
          maximum.fold(java.util.OptionalLong.empty())(java.util.OptionalLong.of)
        )
      case xyz.kd5ujc.core.canonical.SchemaReason.TextSize(actual, minimum, maximum) =>
        new xyz.kd5ujc.dilf4s.error.SchemaReason.TextSize(
          actual,
          minimum,
          maximum.fold(java.util.OptionalLong.empty())(java.util.OptionalLong.of)
        )
      case xyz.kd5ujc.core.canonical.SchemaReason.ArraySize(actual, minimum, maximum) =>
        new xyz.kd5ujc.dilf4s.error.SchemaReason.ArraySize(
          actual,
          minimum,
          maximum.fold(java.util.OptionalInt.empty())(java.util.OptionalInt.of)
        )
      case xyz.kd5ujc.core.canonical.SchemaReason.PatternMismatch(pattern) =>
        new xyz.kd5ujc.dilf4s.error.SchemaReason.PatternMismatch(preview(pattern))
    }

  def jsonDecoderReason(r: xyz.kd5ujc.core.canonical.JsonDecoderReason): xyz.kd5ujc.dilf4s.error.SchemaReason.JsonDecoderReason =
    r match {
      case xyz.kd5ujc.core.canonical.JsonDecoderReason.WrongType(expected, actual) =>
        new xyz.kd5ujc.dilf4s.error.SchemaReason.JsonDecoderReason.WrongType(preview(expected), jsonKind(actual))
      case xyz.kd5ujc.core.canonical.JsonDecoderReason.MissingField =>
        new xyz.kd5ujc.dilf4s.error.SchemaReason.JsonDecoderReason.MissingField()
      case xyz.kd5ujc.core.canonical.JsonDecoderReason.Custom(reason) =>
        new xyz.kd5ujc.dilf4s.error.SchemaReason.JsonDecoderReason.Custom(preview(reason))
    }

  def jsonKind(k: xyz.kd5ujc.core.canonical.JsonKind): xyz.kd5ujc.dilf4s.error.SchemaReason.JsonKind =
    k match {
      case xyz.kd5ujc.core.canonical.JsonKind.Null    => xyz.kd5ujc.dilf4s.error.SchemaReason.JsonKind.NULL
      case xyz.kd5ujc.core.canonical.JsonKind.Boolean => xyz.kd5ujc.dilf4s.error.SchemaReason.JsonKind.BOOLEAN
      case xyz.kd5ujc.core.canonical.JsonKind.Number  => xyz.kd5ujc.dilf4s.error.SchemaReason.JsonKind.NUMBER
      case xyz.kd5ujc.core.canonical.JsonKind.String  => xyz.kd5ujc.dilf4s.error.SchemaReason.JsonKind.STRING
      case xyz.kd5ujc.core.canonical.JsonKind.Array   => xyz.kd5ujc.dilf4s.error.SchemaReason.JsonKind.ARRAY
      case xyz.kd5ujc.core.canonical.JsonKind.Object  => xyz.kd5ujc.dilf4s.error.SchemaReason.JsonKind.OBJECT
    }

  def jsonDecoderPath(p: xyz.kd5ujc.core.canonical.JsonDecoderPath): xyz.kd5ujc.dilf4s.error.SchemaReason.JsonDecoderPath =
    new xyz.kd5ujc.dilf4s.error.SchemaReason.JsonDecoderPath(
      java.util.List.of(p.segments.map(jsonPathSegment)*),
      p.depth
    )

  def jsonPathSegment(s: xyz.kd5ujc.core.canonical.JsonPathSegment): xyz.kd5ujc.dilf4s.error.SchemaReason.JsonPathSegment =
    s match {
      case xyz.kd5ujc.core.canonical.JsonPathSegment.Key(name) =>
        new xyz.kd5ujc.dilf4s.error.SchemaReason.JsonPathSegment.Key(preview(name))
      case xyz.kd5ujc.core.canonical.JsonPathSegment.Index(index) => new xyz.kd5ujc.dilf4s.error.SchemaReason.JsonPathSegment.Index(index)
    }

  /** A range's end, if it has one. */
  def integerBound(
    b: Option[xyz.kd5ujc.core.canonical.IntegerBound]
  ): java.util.Optional[xyz.kd5ujc.dilf4s.error.SchemaReason.IntegerBound] =
    b.fold(java.util.Optional.empty[xyz.kd5ujc.dilf4s.error.SchemaReason.IntegerBound]())(end =>
      java.util.Optional.of(end match {
        case e: xyz.kd5ujc.core.canonical.IntegerBound.Exact =>
          new xyz.kd5ujc.dilf4s.error.SchemaReason.IntegerBound.Exact(e.value.bigInteger)
        case xyz.kd5ujc.core.canonical.IntegerBound.Wide(negative, bits) =>
          new xyz.kd5ujc.dilf4s.error.SchemaReason.IntegerBound.Wide(negative, bits)
      })
    )

  def numberBound(e: xyz.kd5ujc.models.codec_errors.NumberBound): xyz.kd5ujc.dilf4s.error.NumberBound =
    e match {
      case xyz.kd5ujc.models.codec_errors.NumberBound.Digits(digits, limit) => new xyz.kd5ujc.dilf4s.error.NumberBound.Digits(digits, limit)
      case xyz.kd5ujc.models.codec_errors.NumberBound.Scale(scale, limit)   => new xyz.kd5ujc.dilf4s.error.NumberBound.Scale(scale, limit)
      case xyz.kd5ujc.models.codec_errors.NumberBound.Exponents(exponents, limit) =>
        new xyz.kd5ujc.dilf4s.error.NumberBound.Exponents(exponents, limit)
    }

  def unsupportedItem(e: xyz.kd5ujc.models.codec_errors.UnsupportedItem): xyz.kd5ujc.dilf4s.error.UnsupportedItem =
    e match {
      case xyz.kd5ujc.models.codec_errors.UnsupportedItem.FloatOrSimple(info) =>
        new xyz.kd5ujc.dilf4s.error.UnsupportedItem.FloatOrSimple(info)
      case xyz.kd5ujc.models.codec_errors.UnsupportedItem.SimpleValue(value) =>
        new xyz.kd5ujc.dilf4s.error.UnsupportedItem.SimpleValue(value)
      case xyz.kd5ujc.models.codec_errors.UnsupportedItem.IndefiniteLength => new xyz.kd5ujc.dilf4s.error.UnsupportedItem.IndefiniteLength()
      case xyz.kd5ujc.models.codec_errors.UnsupportedItem.ReservedInfo(info) =>
        new xyz.kd5ujc.dilf4s.error.UnsupportedItem.ReservedInfo(info)
      case xyz.kd5ujc.models.codec_errors.UnsupportedItem.Tag(tag)   => new xyz.kd5ujc.dilf4s.error.UnsupportedItem.Tag(tag.bigInteger)
      case xyz.kd5ujc.models.codec_errors.UnsupportedItem.NonTextKey => new xyz.kd5ujc.dilf4s.error.UnsupportedItem.NonTextKey()
    }

  def hashError(e: xyz.kd5ujc.models.hash_errors.HashError): xyz.kd5ujc.dilf4s.error.HashError =
    e match {
      case xyz.kd5ujc.models.hash_errors.HashError.InvalidLength(algorithm, expected, actual) =>
        new xyz.kd5ujc.dilf4s.error.HashError.InvalidLength(Hashes.algorithm(algorithm), expected, actual)
      case xyz.kd5ujc.models.hash_errors.HashError.InvalidHex(offset) => new xyz.kd5ujc.dilf4s.error.HashError.InvalidHex(offset)
      case xyz.kd5ujc.models.hash_errors.HashError.InvalidDomainTag(tag) =>
        new xyz.kd5ujc.dilf4s.error.HashError.InvalidDomainTag(preview(tag))
      case xyz.kd5ujc.models.hash_errors.HashError.InvalidExpansion(refusal, algorithm, limit) =>
        new xyz.kd5ujc.dilf4s.error.HashError.InvalidExpansion(expansionRefusal(refusal), Hashes.algorithm(algorithm), limit)
      case xyz.kd5ujc.models.hash_errors.HashError.UnknownAlgorithm(name) =>
        new xyz.kd5ujc.dilf4s.error.HashError.UnknownAlgorithm(preview(name))
    }

  def cryptoError(e: xyz.kd5ujc.crypto.signing.CryptoError): xyz.kd5ujc.dilf4s.error.CryptoError =
    e match {
      case xyz.kd5ujc.crypto.signing.CryptoError.InvalidEncoding(subject, reason) =>
        new xyz.kd5ujc.dilf4s.error.CryptoError.InvalidEncoding(cryptoSubject(subject), encodingReason(reason))
      case xyz.kd5ujc.crypto.signing.CryptoError.InvalidKey(reason) =>
        new xyz.kd5ujc.dilf4s.error.CryptoError.InvalidKey(keyReason(reason))
      case xyz.kd5ujc.crypto.signing.CryptoError.BackendFailure(operation, cause) =>
        new xyz.kd5ujc.dilf4s.error.CryptoError.BackendFailure(cryptoOperation(operation), cause)
    }

  def scheme(s: xyz.kd5ujc.crypto.signing.CryptoError.Scheme): xyz.kd5ujc.dilf4s.error.CryptoError.Scheme =
    s match {
      case SC.Scheme.Ed25519        => xyz.kd5ujc.dilf4s.error.CryptoError.Scheme.ED25519
      case SC.Scheme.Ed25519Bip32   => xyz.kd5ujc.dilf4s.error.CryptoError.Scheme.ED25519_BIP32
      case SC.Scheme.Secp256k1Ecdsa => xyz.kd5ujc.dilf4s.error.CryptoError.Scheme.SECP256K1_ECDSA
      case SC.Scheme.Bip340         => xyz.kd5ujc.dilf4s.error.CryptoError.Scheme.BIP340
      case SC.Scheme.TaggedSchnorr  => xyz.kd5ujc.dilf4s.error.CryptoError.Scheme.TAGGED_SCHNORR
      case SC.Scheme.P256           => xyz.kd5ujc.dilf4s.error.CryptoError.Scheme.P256
      case SC.Scheme.Ristretto255   => xyz.kd5ujc.dilf4s.error.CryptoError.Scheme.RISTRETTO255
      case SC.Scheme.Bls            => xyz.kd5ujc.dilf4s.error.CryptoError.Scheme.BLS
    }

  def cryptoSubject(s: xyz.kd5ujc.crypto.signing.CryptoError.Subject): xyz.kd5ujc.dilf4s.error.CryptoError.Subject =
    s match {
      case SC.Subject.SigningKey(sc)            => new JC.Subject.SigningKey(scheme(sc))
      case SC.Subject.VerifyingKey(sc)          => new JC.Subject.VerifyingKey(scheme(sc))
      case SC.Subject.Signature(sc)             => new JC.Subject.Signature(scheme(sc))
      case SC.Subject.Bip340Message             => JC.Subject.Input.BIP340_MESSAGE
      case SC.Subject.Bip340AuxiliaryRandomness => JC.Subject.Input.BIP340_AUXILIARY_RANDOMNESS
      case SC.Subject.NonceRandomness           => JC.Subject.Input.NONCE_RANDOMNESS
      case SC.Subject.RistrettoSeed             => JC.Subject.Input.RISTRETTO_SEED
      case SC.Subject.BlsAggregate              => JC.Subject.Input.BLS_AGGREGATE
      case SC.Subject.HashToCurveDst            => JC.Subject.Input.HASH_TO_CURVE_DST
      case SC.Subject.EcrecoverDigest           => JC.Subject.Input.ECRECOVER_DIGEST
      case SC.Subject.EcrecoverSignature        => JC.Subject.Input.ECRECOVER_SIGNATURE
    }

  private def backendFailure(f: xyz.kd5ujc.crypto.signing.CryptoError.BackendFailure): JC.BackendFailure =
    new JC.BackendFailure(cryptoOperation(f.operation), f.cause)

  def decodeFailure(f: xyz.kd5ujc.crypto.signing.CryptoError.DecodeFailure): xyz.kd5ujc.dilf4s.error.CryptoError.DecodeFailure =
    f match {
      case SC.DecodeFailure.Foreign(cause) => new JC.DecodeFailure.Foreign(cause)
      case SC.DecodeFailure.Backend(cause) => new JC.DecodeFailure.Backend(backendFailure(cause))
      case SC.DecodeFailure.Identity       => new JC.DecodeFailure.Identity()
      case SC.DecodeFailure.ZeroScalar     => new JC.DecodeFailure.ZeroScalar()
    }

  def recoveryError(e: xyz.kd5ujc.crypto.signing.Ecrecover.Error): xyz.kd5ujc.dilf4s.error.CryptoError.RecoveryError =
    e match {
      case xyz.kd5ujc.crypto.signing.Ecrecover.Error.DigestLength(actual)      => new JC.RecoveryError.DigestLength(actual)
      case xyz.kd5ujc.crypto.signing.Ecrecover.Error.SignatureLength(actual)   => new JC.RecoveryError.SignatureLength(actual)
      case xyz.kd5ujc.crypto.signing.Ecrecover.Error.InvalidRecoveryId(actual) => new JC.RecoveryError.InvalidRecoveryId(actual)
      case xyz.kd5ujc.crypto.signing.Ecrecover.Error.InvalidPublicKey(fault) =>
        new JC.RecoveryError.InvalidPublicKey(fault match {
          case xyz.kd5ujc.crypto.signing.Ecrecover.KeyFault.Length(actual)         => new JC.KeyFault.Length(actual)
          case xyz.kd5ujc.crypto.signing.Ecrecover.KeyFault.Prefix(actual, length) => new JC.KeyFault.Prefix(actual, length)
          case xyz.kd5ujc.crypto.signing.Ecrecover.KeyFault.NotOnCurve(cause)      => new JC.KeyFault.NotOnCurve(cause)
        })
    }

  def keyReason(r: xyz.kd5ujc.crypto.signing.CryptoError.KeyReason): xyz.kd5ujc.dilf4s.error.CryptoError.KeyReason =
    r match {
      case SC.KeyReason.ScalarRange(sc)           => new JC.KeyReason.ScalarRange(scheme(sc))
      case SC.KeyReason.InvalidPoint(sc)          => new JC.KeyReason.InvalidPoint(scheme(sc))
      case SC.KeyReason.CompressedPoint(sc)       => new JC.KeyReason.CompressedPoint(scheme(sc))
      case SC.KeyReason.Decode(sc, cause)         => new JC.KeyReason.Decode(scheme(sc), decodeFailure(cause))
      case SC.KeyReason.ScalarDecode(sc, cause)   => new JC.KeyReason.ScalarDecode(scheme(sc), decodeFailure(cause))
      case SC.KeyReason.Ed25519Bip32Scalar        => new JC.KeyReason.Ed25519Bip32Scalar()
      case SC.KeyReason.BlsSubgroup               => new JC.KeyReason.BlsSubgroup()
      case SC.KeyReason.Eip2333SeedLength(actual) => new JC.KeyReason.Eip2333SeedLength(actual)
      case SC.KeyReason.Eip2333Index(actual)      => new JC.KeyReason.Eip2333Index(actual)
      case SC.KeyReason.Recovery(cause)           => new JC.KeyReason.Recovery(recoveryError(cause))
    }

  def encodingReason(r: xyz.kd5ujc.crypto.signing.CryptoError.EncodingReason): xyz.kd5ujc.dilf4s.error.CryptoError.EncodingReason =
    r match {
      case SC.EncodingReason.Length(expected, actual) => new JC.EncodingReason.Length(expected, actual)
      case SC.EncodingReason.NonCanonicalEcdsa        => new JC.EncodingReason.NonCanonicalEcdsa()
      case SC.EncodingReason.RistrettoLength(actual)  => new JC.EncodingReason.RistrettoLength(actual)
      case SC.EncodingReason.RistrettoElement(cause)  => new JC.EncodingReason.RistrettoElement(decodeFailure(cause))
      case SC.EncodingReason.RistrettoScalar(cause)   => new JC.EncodingReason.RistrettoScalar(decodeFailure(cause))
      case SC.EncodingReason.BlsDecode(cause)         => new JC.EncodingReason.BlsDecode(backendFailure(cause))
      case SC.EncodingReason.OutsideG2                => new JC.EncodingReason.OutsideG2()
      case SC.EncodingReason.EmptyAggregate           => new JC.EncodingReason.EmptyAggregate()
      case SC.EncodingReason.InvalidDst               => new JC.EncodingReason.InvalidDst()
      case SC.EncodingReason.Recovery(cause)          => new JC.EncodingReason.Recovery(recoveryError(cause))
    }

  def cryptoOperation(o: xyz.kd5ujc.crypto.signing.CryptoError.Operation): xyz.kd5ujc.dilf4s.error.CryptoError.Operation =
    o match {
      case xyz.kd5ujc.crypto.signing.CryptoError.Operation.SecKeyVerify => xyz.kd5ujc.dilf4s.error.CryptoError.Operation.SEC_KEY_VERIFY
      case xyz.kd5ujc.crypto.signing.CryptoError.Operation.PubkeyParse  => xyz.kd5ujc.dilf4s.error.CryptoError.Operation.PUBKEY_PARSE
      case xyz.kd5ujc.crypto.signing.CryptoError.Operation.Verify       => xyz.kd5ujc.dilf4s.error.CryptoError.Operation.VERIFY
      case xyz.kd5ujc.crypto.signing.CryptoError.Operation.PrivKeyTweakAdd =>
        xyz.kd5ujc.dilf4s.error.CryptoError.Operation.PRIV_KEY_TWEAK_ADD
      case xyz.kd5ujc.crypto.signing.CryptoError.Operation.PubKeyTweakAdd => xyz.kd5ujc.dilf4s.error.CryptoError.Operation.PUB_KEY_TWEAK_ADD
      case xyz.kd5ujc.crypto.signing.CryptoError.Operation.SignSchnorr    => xyz.kd5ujc.dilf4s.error.CryptoError.Operation.SIGN_SCHNORR
      case xyz.kd5ujc.crypto.signing.CryptoError.Operation.VerifySchnorr  => xyz.kd5ujc.dilf4s.error.CryptoError.Operation.VERIFY_SCHNORR
      case xyz.kd5ujc.crypto.signing.CryptoError.Operation.BlsSecret      => xyz.kd5ujc.dilf4s.error.CryptoError.Operation.BLS_SECRET
      case xyz.kd5ujc.crypto.signing.CryptoError.Operation.BlsG1Decode    => xyz.kd5ujc.dilf4s.error.CryptoError.Operation.BLS_G1_DECODE
      case xyz.kd5ujc.crypto.signing.CryptoError.Operation.BlsG2Decode    => xyz.kd5ujc.dilf4s.error.CryptoError.Operation.BLS_G2_DECODE
      case xyz.kd5ujc.crypto.signing.CryptoError.Operation.BlsPublicKey   => xyz.kd5ujc.dilf4s.error.CryptoError.Operation.BLS_PUBLIC_KEY
      case xyz.kd5ujc.crypto.signing.CryptoError.Operation.BlsSign        => xyz.kd5ujc.dilf4s.error.CryptoError.Operation.BLS_SIGN
      case xyz.kd5ujc.crypto.signing.CryptoError.Operation.BlsVerify      => xyz.kd5ujc.dilf4s.error.CryptoError.Operation.BLS_VERIFY
      case xyz.kd5ujc.crypto.signing.CryptoError.Operation.BlsAggregate   => xyz.kd5ujc.dilf4s.error.CryptoError.Operation.BLS_AGGREGATE
      case xyz.kd5ujc.crypto.signing.CryptoError.Operation.BlsPairing     => xyz.kd5ujc.dilf4s.error.CryptoError.Operation.BLS_PAIRING
      case xyz.kd5ujc.crypto.signing.CryptoError.Operation.BlsHashToCurve => xyz.kd5ujc.dilf4s.error.CryptoError.Operation.BLS_HASH_TO_CURVE
      case xyz.kd5ujc.crypto.signing.CryptoError.Operation.BlsMaster      => xyz.kd5ujc.dilf4s.error.CryptoError.Operation.BLS_MASTER
      case xyz.kd5ujc.crypto.signing.CryptoError.Operation.BlsChild       => xyz.kd5ujc.dilf4s.error.CryptoError.Operation.BLS_CHILD
    }

  def keyError(e: xyz.kd5ujc.crypto.keys.KeyError): xyz.kd5ujc.dilf4s.error.KeyError =
    e match {
      case xyz.kd5ujc.crypto.keys.KeyError.InvalidEntropy(_)  => new xyz.kd5ujc.dilf4s.error.KeyError.InvalidEntropy(e.message)
      case xyz.kd5ujc.crypto.keys.KeyError.InvalidMnemonic(_) => new xyz.kd5ujc.dilf4s.error.KeyError.InvalidMnemonic(e.message)
      case xyz.kd5ujc.crypto.keys.KeyError.InvalidWordList(_, _) =>
        new xyz.kd5ujc.dilf4s.error.KeyError.InvalidWordList(e.message, java.util.Optional.empty[xyz.kd5ujc.dilf4s.error.Preview]())
      case xyz.kd5ujc.crypto.keys.KeyError.InvalidPassphrase(_) =>
        new xyz.kd5ujc.dilf4s.error.KeyError.InvalidPassphrase(e.message)
      case xyz.kd5ujc.crypto.keys.KeyError.InvalidDerivation(_) =>
        new xyz.kd5ujc.dilf4s.error.KeyError.InvalidDerivation(e.message)
      case xyz.kd5ujc.crypto.keys.KeyError.InvalidPath(reason) =>
        new xyz.kd5ujc.dilf4s.error.KeyError.InvalidPath(pathRefusal(reason.refusal), e.message)
    }

  def vrfError(e: xyz.kd5ujc.crypto.vrf.VrfError): xyz.kd5ujc.dilf4s.error.VrfError =
    e match {
      case xyz.kd5ujc.crypto.vrf.VrfError.Malformed(subject, expected, actual) =>
        new xyz.kd5ujc.dilf4s.error.VrfError.Malformed(vrfSubject(subject), expected, actual)
      case xyz.kd5ujc.crypto.vrf.VrfError.InvalidPublicKey    => new xyz.kd5ujc.dilf4s.error.VrfError.InvalidPublicKey()
      case xyz.kd5ujc.crypto.vrf.VrfError.SmallOrderPublicKey => new xyz.kd5ujc.dilf4s.error.VrfError.SmallOrderPublicKey()
      case xyz.kd5ujc.crypto.vrf.VrfError.InvalidGamma        => new xyz.kd5ujc.dilf4s.error.VrfError.InvalidGamma()
      case xyz.kd5ujc.crypto.vrf.VrfError.NonCanonicalScalar  => new xyz.kd5ujc.dilf4s.error.VrfError.NonCanonicalScalar()
      case xyz.kd5ujc.crypto.vrf.VrfError.ChallengeMismatch   => new xyz.kd5ujc.dilf4s.error.VrfError.ChallengeMismatch()
      case xyz.kd5ujc.crypto.vrf.VrfError.KeyMismatch         => new xyz.kd5ujc.dilf4s.error.VrfError.KeyMismatch()
      case xyz.kd5ujc.crypto.vrf.VrfError.HashToCurveFailed(reason) =>
        new xyz.kd5ujc.dilf4s.error.VrfError.HashToCurveFailed(hashToCurve(reason))
    }

  def vrfSubject(s: xyz.kd5ujc.crypto.vrf.VrfError.Subject): xyz.kd5ujc.dilf4s.error.VrfError.Subject =
    s match {
      case xyz.kd5ujc.crypto.vrf.VrfError.Subject.SigningKey(_) => xyz.kd5ujc.dilf4s.error.VrfError.Subject.SIGNING_KEY
      case xyz.kd5ujc.crypto.vrf.VrfError.Subject.PublicKey(_)  => xyz.kd5ujc.dilf4s.error.VrfError.Subject.PUBLIC_KEY
      case xyz.kd5ujc.crypto.vrf.VrfError.Subject.Proof(_)      => xyz.kd5ujc.dilf4s.error.VrfError.Subject.PROOF
      case xyz.kd5ujc.crypto.vrf.VrfError.Subject.Seed          => xyz.kd5ujc.dilf4s.error.VrfError.Subject.SEED
    }

  def hashToCurve(r: xyz.kd5ujc.crypto.vrf.VrfError.HashToCurveReason): xyz.kd5ujc.dilf4s.error.VrfError.HashToCurveReason =
    r match {
      case xyz.kd5ujc.crypto.vrf.VrfError.HashToCurveReason.CountersExhausted =>
        new xyz.kd5ujc.dilf4s.error.VrfError.HashToCurveReason.CountersExhausted()
      case xyz.kd5ujc.crypto.vrf.VrfError.HashToCurveReason.Elligator2NoPoint =>
        new xyz.kd5ujc.dilf4s.error.VrfError.HashToCurveReason.Elligator2NoPoint()
      case xyz.kd5ujc.crypto.vrf.VrfError.HashToCurveReason.PointDecode(cause) =>
        new xyz.kd5ujc.dilf4s.error.VrfError.HashToCurveReason.PointDecode(cause)
    }

  def kesError(e: xyz.kd5ujc.crypto.kes.KesError): xyz.kd5ujc.dilf4s.error.KesError =
    e match {
      case xyz.kd5ujc.crypto.kes.KesError.Malformed(reason) => new xyz.kd5ujc.dilf4s.error.KesError.Malformed(kesMalformed(reason))
      case xyz.kd5ujc.crypto.kes.KesError.PeriodOutOfRange(period, first, total) =>
        new xyz.kd5ujc.dilf4s.error.KesError.PeriodOutOfRange(period, first, total)
      case xyz.kd5ujc.crypto.kes.KesError.Exhausted(period) => new xyz.kd5ujc.dilf4s.error.KesError.Exhausted(period)
      case xyz.kd5ujc.crypto.kes.KesError.InconsistentKey(reason) =>
        new xyz.kd5ujc.dilf4s.error.KesError.InconsistentKey(kesInconsistency(reason))
    }

  def kesSubject(s: xyz.kd5ujc.crypto.kes.KesError.Subject): xyz.kd5ujc.dilf4s.error.KesError.Subject =
    s match {
      case xyz.kd5ujc.crypto.kes.KesError.Subject.Seed         => xyz.kd5ujc.dilf4s.error.KesError.Subject.SEED
      case xyz.kd5ujc.crypto.kes.KesError.Subject.SigningKey   => xyz.kd5ujc.dilf4s.error.KesError.Subject.SIGNING_KEY
      case xyz.kd5ujc.crypto.kes.KesError.Subject.VerifyingKey => xyz.kd5ujc.dilf4s.error.KesError.Subject.VERIFYING_KEY
      case xyz.kd5ujc.crypto.kes.KesError.Subject.Signature    => xyz.kd5ujc.dilf4s.error.KesError.Subject.SIGNATURE
    }

  def kesMalformed(r: xyz.kd5ujc.crypto.kes.KesError.MalformedReason): xyz.kd5ujc.dilf4s.error.KesError.MalformedReason =
    r match {
      case xyz.kd5ujc.crypto.kes.KesError.MalformedReason.Width(subject, expected, actual) =>
        new xyz.kd5ujc.dilf4s.error.KesError.MalformedReason.Width(kesSubject(subject), expected, actual)
      case xyz.kd5ujc.crypto.kes.KesError.MalformedReason.Depth(actual, max) =>
        new xyz.kd5ujc.dilf4s.error.KesError.MalformedReason.Depth(actual, max)
      case xyz.kd5ujc.crypto.kes.KesError.MalformedReason.Height(actual, max) =>
        new xyz.kd5ujc.dilf4s.error.KesError.MalformedReason.Height(actual, max)
      case xyz.kd5ujc.crypto.kes.KesError.MalformedReason.Heights(superHeight, subHeight, max) =>
        new xyz.kd5ujc.dilf4s.error.KesError.MalformedReason.Heights(superHeight, subHeight, max)
      case xyz.kd5ujc.crypto.kes.KesError.MalformedReason.HashOutput(outputSize, minimum) =>
        new xyz.kd5ujc.dilf4s.error.KesError.MalformedReason.HashOutput(outputSize, minimum)
    }

  def kesTree(t: xyz.kd5ujc.crypto.kes.KesError.TreeRole): xyz.kd5ujc.dilf4s.error.KesError.TreeRole =
    t match {
      case xyz.kd5ujc.crypto.kes.KesError.TreeRole.Sum   => xyz.kd5ujc.dilf4s.error.KesError.TreeRole.SUM
      case xyz.kd5ujc.crypto.kes.KesError.TreeRole.Super => xyz.kd5ujc.dilf4s.error.KesError.TreeRole.SUPER
      case xyz.kd5ujc.crypto.kes.KesError.TreeRole.Sub   => xyz.kd5ujc.dilf4s.error.KesError.TreeRole.SUB
    }

  def kesInconsistency(r: xyz.kd5ujc.crypto.kes.KesError.Inconsistency): xyz.kd5ujc.dilf4s.error.KesError.Inconsistency =
    r match {
      case xyz.kd5ujc.crypto.kes.KesError.Inconsistency.RightSeed(height) =>
        new xyz.kd5ujc.dilf4s.error.KesError.Inconsistency.RightSeed(height)
      case xyz.kd5ujc.crypto.kes.KesError.Inconsistency.RightSeedState(period, height) =>
        new xyz.kd5ujc.dilf4s.error.KesError.Inconsistency.RightSeedState(period, height)
      case xyz.kd5ujc.crypto.kes.KesError.Inconsistency.ActiveSubtree(height) =>
        new xyz.kd5ujc.dilf4s.error.KesError.Inconsistency.ActiveSubtree(height)
      case xyz.kd5ujc.crypto.kes.KesError.Inconsistency.LeafKey => new xyz.kd5ujc.dilf4s.error.KesError.Inconsistency.LeafKey()
      case xyz.kd5ujc.crypto.kes.KesError.Inconsistency.LeafNotErased(tree) =>
        new xyz.kd5ujc.dilf4s.error.KesError.Inconsistency.LeafNotErased(kesTree(tree))
      case xyz.kd5ujc.crypto.kes.KesError.Inconsistency.ErasedLeaf(tree) =>
        new xyz.kd5ujc.dilf4s.error.KesError.Inconsistency.ErasedLeaf(kesTree(tree))
      case xyz.kd5ujc.crypto.kes.KesError.Inconsistency.UncertifiedSubtree =>
        new xyz.kd5ujc.dilf4s.error.KesError.Inconsistency.UncertifiedSubtree()
    }

  def sigmaError(e: xyz.kd5ujc.crypto.sigma.SigmaError): xyz.kd5ujc.dilf4s.error.SigmaError = {
    import scala.jdk.OptionConverters._
    import xyz.kd5ujc.crypto.sigma.{SigmaError => S, Secp256k1Group}
    import xyz.kd5ujc.dilf4s.error.{SigmaError => J}
    def role(r: S.PointRole): J.PointRole = r match {
      case S.PointRole.PublicKey => J.PointRole.PK
      case S.PointRole.G         => J.PointRole.G
      case S.PointRole.H         => J.PointRole.H
      case S.PointRole.U         => J.PointRole.U
      case S.PointRole.V         => J.PointRole.V
    }
    def proposition(k: S.PropositionKind): J.PropositionType = k match {
      case S.PropositionKind.Dlog      => J.PropositionType.DLOG
      case S.PropositionKind.DhTuple   => J.PropositionType.DHTUPLE
      case S.PropositionKind.And       => J.PropositionType.AND
      case S.PropositionKind.Or        => J.PropositionType.OR
      case S.PropositionKind.Threshold => J.PropositionType.THRESHOLD
    }
    def valueKind(k: xyz.kd5ujc.core.canonical.ValueKind): J.ValueKind = k match {
      case xyz.kd5ujc.core.canonical.ValueKind.Null     => J.ValueKind.NULL
      case xyz.kd5ujc.core.canonical.ValueKind.Bool     => J.ValueKind.BOOL
      case xyz.kd5ujc.core.canonical.ValueKind.Int      => J.ValueKind.INT
      case xyz.kd5ujc.core.canonical.ValueKind.Rational => J.ValueKind.RATIONAL
      case xyz.kd5ujc.core.canonical.ValueKind.Text     => J.ValueKind.TEXT
      case xyz.kd5ujc.core.canonical.ValueKind.Bytes    => J.ValueKind.BYTES
      case xyz.kd5ujc.core.canonical.ValueKind.Array    => J.ValueKind.ARRAY
      case xyz.kd5ujc.core.canonical.ValueKind.Map      => J.ValueKind.MAP
    }
    def reason(r: S.PropositionReason): J.PropositionReason = r match {
      case S.PropositionReason.Identity(r)         => new J.PropositionReason.Identity(role(r))
      case S.PropositionReason.Depth(max)          => new J.PropositionReason.Depth(max.toLong)
      case S.PropositionReason.Leaves(max)         => new J.PropositionReason.Leaves(max.toLong)
      case S.PropositionReason.Threshold(k, n)     => new J.PropositionReason.Threshold(k.toLong, n.toLong)
      case S.PropositionReason.EmptyChildren       => new J.PropositionReason.EmptyChildren()
      case S.PropositionReason.Children(max)       => new J.PropositionReason.Children(max.toLong)
      case S.PropositionReason.Weight(max)         => new J.PropositionReason.Weight(max)
      case S.PropositionReason.PointBytes(r, kind) => new J.PropositionReason.PointBytes(role(r), kind.map(valueKind).toJava)
      case S.PropositionReason.ChildrenArray       => new J.PropositionReason.ChildrenArray()
      case S.PropositionReason.ThresholdInteger    => new J.PropositionReason.ThresholdInteger()
      case S.PropositionReason.UnknownType         => new J.PropositionReason.UnknownType()
      case S.PropositionReason.ExpectedObject      => new J.PropositionReason.ExpectedObject()
      case S.PropositionReason.Fields(k, count)    => new J.PropositionReason.Fields(proposition(k), count.toLong)
    }
    def decode(d: Secp256k1Group.DecodeError): J.GroupDecodeReason = d match {
      case Secp256k1Group.DecodeError.Width(expected, actual) => new J.GroupDecodeReason.Width(expected, actual)
      case Secp256k1Group.DecodeError.InvalidPrefix(actual)   => new J.GroupDecodeReason.InvalidPrefix(actual)
      case Secp256k1Group.DecodeError.CoordinateRange         => new J.GroupDecodeReason.CoordinateRange()
      case Secp256k1Group.DecodeError.NotOnCurve(cause)       => new J.GroupDecodeReason.NotOnCurve(cause)
      case Secp256k1Group.DecodeError.ForeignPoint            => new J.GroupDecodeReason.ForeignPoint()
      case Secp256k1Group.DecodeError.NonCanonicalEncoding    => new J.GroupDecodeReason.NonCanonicalEncoding()
    }
    e match {
      case S.InvalidProposition(r)         => new J.InvalidProposition(reason(r))
      case S.InvalidPoint(r, cause)        => new J.InvalidPoint(role(r), decode(cause))
      case S.ProofLength(expected, actual) => new J.ProofLength(expected, actual)
      case S.ResponseOutOfRange            => new J.ResponseOutOfRange()
    }
  }

  private def zkOperation(o: xyz.kd5ujc.crypto.zk.ZkError.Operation): xyz.kd5ujc.dilf4s.error.ZkError.Operation =
    o match {
      case xyz.kd5ujc.crypto.zk.ZkError.Operation.Add     => xyz.kd5ujc.dilf4s.error.ZkError.Operation.ADD
      case xyz.kd5ujc.crypto.zk.ZkError.Operation.Mul     => xyz.kd5ujc.dilf4s.error.ZkError.Operation.MUL
      case xyz.kd5ujc.crypto.zk.ZkError.Operation.Pairing => xyz.kd5ujc.dilf4s.error.ZkError.Operation.PAIRING
    }

  def zkMalformed(r: xyz.kd5ujc.crypto.zk.ZkError.MalformedReason): xyz.kd5ujc.dilf4s.error.ZkError.MalformedReason = {
    import xyz.kd5ujc.crypto.zk.{ZkError => S}
    import xyz.kd5ujc.dilf4s.error.{ZkError => J}
    def encoding(e: S.Encoding): J.Encoding = e match {
      case S.Encoding.G1Point => J.Encoding.G1_POINT
      case S.Encoding.G2Point => J.Encoding.G2_POINT
      case S.Encoding.Scalar  => J.Encoding.SCALAR
    }
    def coordinate(c: S.Coordinate): J.Coordinate = c match {
      case S.Coordinate.G1X     => J.Coordinate.G1_X
      case S.Coordinate.G1Y     => J.Coordinate.G1_Y
      case S.Coordinate.G2XImag => J.Coordinate.G2_X_IMAG
      case S.Coordinate.G2XReal => J.Coordinate.G2_X_REAL
      case S.Coordinate.G2YImag => J.Coordinate.G2_Y_IMAG
      case S.Coordinate.G2YReal => J.Coordinate.G2_Y_REAL
      case S.Coordinate.Fp2Real => J.Coordinate.FP2_REAL
      case S.Coordinate.Fp2Imag => J.Coordinate.FP2_IMAG
    }
    r match {
      case S.MalformedReason.Width(e, expected, actual) => new J.MalformedReason.Width(encoding(e), expected, actual)
      case S.MalformedReason.PairingInputWidth(actual)  => new J.MalformedReason.PairingInputWidth(actual)
      case S.MalformedReason.NonCanonical(c)            => new J.MalformedReason.NonCanonical(coordinate(c))
      case S.MalformedReason.Backend(o, status, width)  => new J.MalformedReason.Backend(zkOperation(o), status, width)
      case S.MalformedReason.BackendFailure(o, width, cause) =>
        new J.MalformedReason.BackendFailure(zkOperation(o), width, cause)
    }
  }

  def zkPoint(r: xyz.kd5ujc.crypto.zk.ZkError.PointReason): xyz.kd5ujc.dilf4s.error.ZkError.PointReason = {
    import xyz.kd5ujc.crypto.zk.{ZkError => S}
    import xyz.kd5ujc.dilf4s.error.{ZkError => J}
    r match {
      case S.PointReason.NotOnCurve(S.Group.G1)    => new J.PointReason.NotOnCurve(J.Group.G1)
      case S.PointReason.NotOnCurve(S.Group.G2)    => new J.PointReason.NotOnCurve(J.Group.G2)
      case S.PointReason.NotInSubgroup             => new J.PointReason.NotInSubgroup()
      case S.PointReason.Backend(o, status, width) => new J.PointReason.Backend(zkOperation(o), status, width)
    }
  }

  def zkError(e: xyz.kd5ujc.crypto.zk.ZkError): xyz.kd5ujc.dilf4s.error.ZkError =
    e match {
      case xyz.kd5ujc.crypto.zk.ZkError.Malformed(reason)    => new xyz.kd5ujc.dilf4s.error.ZkError.Malformed(zkMalformed(reason))
      case xyz.kd5ujc.crypto.zk.ZkError.InvalidPoint(reason) => new xyz.kd5ujc.dilf4s.error.ZkError.InvalidPoint(zkPoint(reason))
    }

  def groth16Error(e: xyz.kd5ujc.crypto.zk.Groth16Error): xyz.kd5ujc.dilf4s.error.Groth16Error = {
    import xyz.kd5ujc.crypto.zk.{Groth16Error => S}
    import xyz.kd5ujc.dilf4s.error.{Groth16Error => J}
    def malformed(r: S.MalformedReason): J.MalformedReason = r match {
      case S.MalformedReason.Width(subject, expected, actual) =>
        val s = subject match {
          case S.Subject.Proof         => J.Subject.PROOF
          case S.Subject.ProgramVKey   => J.Subject.PROGRAM_VKEY
          case S.Subject.Sp1ProofBytes => J.Subject.PROOF_BYTES
        }
        new J.MalformedReason.Width(s, expected, actual)
      case S.MalformedReason.EmptyIc                            => new J.MalformedReason.EmptyIc()
      case S.MalformedReason.NonCanonical(S.ProofCoordinate.AX) => new J.MalformedReason.NonCanonical(J.Coordinate.A_X)
      case S.MalformedReason.NonCanonical(S.ProofCoordinate.AY) => new J.MalformedReason.NonCanonical(J.Coordinate.A_Y)
      case S.MalformedReason.InputCount(expected, actual)       => new J.MalformedReason.InputCount(expected.toLong, actual.toLong)
      case S.MalformedReason.Curve(cause)                       => new J.MalformedReason.Curve(zkMalformed(cause.reason))
    }
    def invalid(r: S.InvalidReason): J.InvalidReason = r match {
      case S.InvalidReason.Identity(point) =>
        val p = point match {
          case S.ProofPoint.A => J.ProofPoint.A
          case S.ProofPoint.B => J.ProofPoint.B
          case S.ProofPoint.C => J.ProofPoint.C
        }
        new J.InvalidReason.Identity(p)
      case S.InvalidReason.InputNotInField(index) => new J.InvalidReason.InputNotInField(index.toLong)
      case S.InvalidReason.Curve(cause)           => new J.InvalidReason.Curve(zkPoint(cause.reason))
    }
    e match {
      case S.Malformed(reason)    => new J.Malformed(malformed(reason))
      case S.InvalidProof(reason) => new J.InvalidProof(invalid(reason))
      case S.PairingCheckFailed   => new J.PairingCheckFailed()
      case S.Rejected(framing) =>
        val f = framing match {
          case S.Framing.Selector => J.Framing.SELECTOR
          case S.Framing.ExitCode => J.Framing.EXIT_CODE
          case S.Framing.VkRoot   => J.Framing.VK_ROOT
        }
        new J.Rejected(f)
    }
  }

  def merkleError(e: xyz.kd5ujc.accumulators.merkle.MerkleError): xyz.kd5ujc.dilf4s.error.MerkleError =
    e match {
      case xyz.kd5ujc.accumulators.merkle.MerkleError.IndexOutOfRange(index, size) =>
        new xyz.kd5ujc.dilf4s.error.MerkleError.IndexOutOfRange(index.bigInteger, size.bigInteger)
      case xyz.kd5ujc.accumulators.merkle.MerkleError.InvalidSizes(oldSize, newSize) =>
        new xyz.kd5ujc.dilf4s.error.MerkleError.InvalidSizes(oldSize.bigInteger, newSize.bigInteger)
      case xyz.kd5ujc.accumulators.merkle.MerkleError.InvalidProof(reason) =>
        new xyz.kd5ujc.dilf4s.error.MerkleError.InvalidProof(reason.message)
      case xyz.kd5ujc.accumulators.merkle.MerkleError.RootMismatch(expected, computed) =>
        new xyz.kd5ujc.dilf4s.error.MerkleError.RootMismatch(expected.toHex, computed.toHex)
      case xyz.kd5ujc.accumulators.merkle.MerkleError.Encoding(reason) => new xyz.kd5ujc.dilf4s.error.MerkleError.Encoding(reason.message)
      case xyz.kd5ujc.accumulators.merkle.MerkleError.TooLarge(limit)  => new xyz.kd5ujc.dilf4s.error.MerkleError.TooLarge(limit)
    }

  def poseidonError(e: xyz.kd5ujc.models.proofs_errors.PoseidonError): xyz.kd5ujc.dilf4s.error.PoseidonError =
    e match {
      case xyz.kd5ujc.models.proofs_errors.PoseidonError.InputCount(count, max) =>
        new xyz.kd5ujc.dilf4s.error.PoseidonError.InputCount(count, max)
      case xyz.kd5ujc.models.proofs_errors.PoseidonError.NonCanonical(bits) => new xyz.kd5ujc.dilf4s.error.PoseidonError.NonCanonical(bits)
    }

  def poseidonMerkleError(e: xyz.kd5ujc.accumulators.poseidon.PoseidonMerkleError): xyz.kd5ujc.dilf4s.error.PoseidonMerkleError =
    e match {
      case xyz.kd5ujc.accumulators.poseidon.PoseidonMerkleError.Position(positionBits, depth) =>
        new xyz.kd5ujc.dilf4s.error.PoseidonMerkleError.Position(positionBits, depth)
      case xyz.kd5ujc.accumulators.poseidon.PoseidonMerkleError.Depth(depth) =>
        new xyz.kd5ujc.dilf4s.error.PoseidonMerkleError.Depth(depth)
      case xyz.kd5ujc.accumulators.poseidon.PoseidonMerkleError.OccupiedPosition(positionBits) =>
        new xyz.kd5ujc.dilf4s.error.PoseidonMerkleError.OccupiedPosition(positionBits)
      case xyz.kd5ujc.accumulators.poseidon.PoseidonMerkleError.Encoding(reason) =>
        new xyz.kd5ujc.dilf4s.error.PoseidonMerkleError.Encoding(reason.message)
      case xyz.kd5ujc.accumulators.poseidon.PoseidonMerkleError.DepthMismatch(expected, actual) =>
        new xyz.kd5ujc.dilf4s.error.PoseidonMerkleError.DepthMismatch(expected, actual)
    }

  def trieError(e: xyz.kd5ujc.accumulators.trie.TrieError): xyz.kd5ujc.dilf4s.error.TrieError =
    e match {
      case xyz.kd5ujc.accumulators.trie.TrieError.InvalidKey(reason)   => new xyz.kd5ujc.dilf4s.error.TrieError.InvalidKey(reason.message)
      case xyz.kd5ujc.accumulators.trie.TrieError.MissingNode(hash)    => new xyz.kd5ujc.dilf4s.error.TrieError.MissingNode(hash.toHex)
      case xyz.kd5ujc.accumulators.trie.TrieError.InvalidNode(reason)  => new xyz.kd5ujc.dilf4s.error.TrieError.InvalidNode(reason.message)
      case xyz.kd5ujc.accumulators.trie.TrieError.InvalidProof(reason) => new xyz.kd5ujc.dilf4s.error.TrieError.InvalidProof(reason.message)
      case xyz.kd5ujc.accumulators.trie.TrieError.RootMismatch(expected, computed) =>
        new xyz.kd5ujc.dilf4s.error.TrieError.RootMismatch(expected.toHex, computed.toHex)
      case xyz.kd5ujc.accumulators.trie.TrieError.Encoding(reason)  => new xyz.kd5ujc.dilf4s.error.TrieError.Encoding(reason.message)
      case xyz.kd5ujc.accumulators.trie.TrieError.NotCovered(query) => new xyz.kd5ujc.dilf4s.error.TrieError.NotCovered(query.label)
      case xyz.kd5ujc.accumulators.trie.TrieError.TooLarge(limit)   => new xyz.kd5ujc.dilf4s.error.TrieError.TooLarge(limit)
    }

  def stateKeyError(e: xyz.kd5ujc.models.codec_errors.StateKeyError): xyz.kd5ujc.dilf4s.error.StateKeyError =
    e match {
      case xyz.kd5ujc.models.codec_errors.StateKeyError.Empty          => new xyz.kd5ujc.dilf4s.error.StateKeyError.Empty()
      case xyz.kd5ujc.models.codec_errors.StateKeyError.TooLong(limit) => new xyz.kd5ujc.dilf4s.error.StateKeyError.TooLong(limit)
      case xyz.kd5ujc.models.codec_errors.StateKeyError.NotUtf8        => new xyz.kd5ujc.dilf4s.error.StateKeyError.NotUtf8()
      case xyz.kd5ujc.models.codec_errors.StateKeyError.TooManySegments(key, limit) =>
        new xyz.kd5ujc.dilf4s.error.StateKeyError.TooManySegments(preview(key), limit)
      case xyz.kd5ujc.models.codec_errors.StateKeyError.InvalidSegment(key, segment) =>
        new xyz.kd5ujc.dilf4s.error.StateKeyError.InvalidSegment(preview(key), segment)
      case xyz.kd5ujc.models.codec_errors.StateKeyError.SegmentTooLong(key, segment, limit) =>
        new xyz.kd5ujc.dilf4s.error.StateKeyError.SegmentTooLong(preview(key), segment, limit)
      case xyz.kd5ujc.models.codec_errors.StateKeyError.NamespaceFull(namespace) =>
        new xyz.kd5ujc.dilf4s.error.StateKeyError.NamespaceFull(preview(namespace))
    }

  def storeError(e: xyz.kd5ujc.storage.StoreError): xyz.kd5ujc.dilf4s.error.StoreError =
    e match {
      case xyz.kd5ujc.storage.StoreError.Encoding(context, reason) =>
        new xyz.kd5ujc.dilf4s.error.StoreError.Encoding(context.label, reason.message)
      case xyz.kd5ujc.storage.StoreError.NotFound(keyBytes, prefix) =>
        new xyz.kd5ujc.dilf4s.error.StoreError.NotFound(keyBytes, preview(prefix))
      case xyz.kd5ujc.storage.StoreError.VersionConflict(expected, actual) =>
        new xyz.kd5ujc.dilf4s.error.StoreError.VersionConflict(expected, actual)
      case xyz.kd5ujc.storage.StoreError.UnknownVersion(requested, latest) =>
        new xyz.kd5ujc.dilf4s.error.StoreError.UnknownVersion(requested, latest)
      case xyz.kd5ujc.storage.StoreError.Pruned(requested, floor) =>
        new xyz.kd5ujc.dilf4s.error.StoreError.Pruned(requested, floor)
      case xyz.kd5ujc.storage.StoreError.Backend(operation, cause) =>
        new xyz.kd5ujc.dilf4s.error.StoreError.Backend(backendOperation(operation), cause)
      case xyz.kd5ujc.storage.StoreError.Corrupt(reason)       => new xyz.kd5ujc.dilf4s.error.StoreError.Corrupt(reason.message)
      case xyz.kd5ujc.storage.StoreError.InvalidConfig(reason) => new xyz.kd5ujc.dilf4s.error.StoreError.InvalidConfig(configReason(reason))
    }

  def backendOperation(o: xyz.kd5ujc.storage.BackendOperation): xyz.kd5ujc.dilf4s.error.StoreError.BackendOperation =
    o match {
      case xyz.kd5ujc.storage.BackendOperation.LoadLibrary => xyz.kd5ujc.dilf4s.error.StoreError.BackendOperation.Call.LOAD_LIBRARY
      case xyz.kd5ujc.storage.BackendOperation.Compact     => xyz.kd5ujc.dilf4s.error.StoreError.BackendOperation.Call.COMPACT
      case xyz.kd5ujc.storage.BackendOperation.Get         => xyz.kd5ujc.dilf4s.error.StoreError.BackendOperation.Call.GET
      case xyz.kd5ujc.storage.BackendOperation.MultiGet    => xyz.kd5ujc.dilf4s.error.StoreError.BackendOperation.Call.MULTI_GET
      case xyz.kd5ujc.storage.BackendOperation.BatchPut    => xyz.kd5ujc.dilf4s.error.StoreError.BackendOperation.Call.BATCH_PUT
      case xyz.kd5ujc.storage.BackendOperation.BatchDelete => xyz.kd5ujc.dilf4s.error.StoreError.BackendOperation.Call.BATCH_DELETE
      case xyz.kd5ujc.storage.BackendOperation.Write       => xyz.kd5ujc.dilf4s.error.StoreError.BackendOperation.Call.WRITE
      case xyz.kd5ujc.storage.BackendOperation.Seek        => xyz.kd5ujc.dilf4s.error.StoreError.BackendOperation.Call.SEEK
      case xyz.kd5ujc.storage.BackendOperation.Iterate     => xyz.kd5ujc.dilf4s.error.StoreError.BackendOperation.Call.ITERATE
      case xyz.kd5ujc.storage.BackendOperation.Status      => xyz.kd5ujc.dilf4s.error.StoreError.BackendOperation.Call.STATUS
      case xyz.kd5ujc.storage.BackendOperation.Open(path)  => new xyz.kd5ujc.dilf4s.error.StoreError.BackendOperation.Open(path)
    }

  def configReason(r: xyz.kd5ujc.storage.ConfigReason): xyz.kd5ujc.dilf4s.error.StoreError.ConfigReason =
    r match {
      case xyz.kd5ujc.storage.ConfigReason.ScanChunkSize(actual, minimum) =>
        new xyz.kd5ujc.dilf4s.error.StoreError.ConfigReason.ScanChunkSize(actual, minimum)
      case xyz.kd5ujc.storage.ConfigReason.BlockCacheBytes(actual, minimum) =>
        new xyz.kd5ujc.dilf4s.error.StoreError.ConfigReason.BlockCacheBytes(actual, minimum)
    }

  def versionedTrieError(e: xyz.kd5ujc.accumulators.versioned.VersionedTrieError): xyz.kd5ujc.dilf4s.error.VersionedTrieError =
    e match {
      case xyz.kd5ujc.accumulators.versioned.VersionedTrieError.Key(error) =>
        new xyz.kd5ujc.dilf4s.error.VersionedTrieError.Key(stateKeyError(error))
      case xyz.kd5ujc.accumulators.versioned.VersionedTrieError.InvalidVersion(reason) =>
        new xyz.kd5ujc.dilf4s.error.VersionedTrieError.InvalidVersion(reason.message)
      case xyz.kd5ujc.accumulators.versioned.VersionedTrieError.Empty => new xyz.kd5ujc.dilf4s.error.VersionedTrieError.Empty()
      case xyz.kd5ujc.accumulators.versioned.VersionedTrieError.VersionNotIncreasing(head, next) =>
        new xyz.kd5ujc.dilf4s.error.VersionedTrieError.VersionNotIncreasing(head, next)
      case xyz.kd5ujc.accumulators.versioned.VersionedTrieError.VersionConflict(expected, actual) =>
        new xyz.kd5ujc.dilf4s.error.VersionedTrieError.VersionConflict(
          expected.fold(java.util.Optional.empty[String]())(x => java.util.Optional.of(x)),
          actual.fold(java.util.Optional.empty[String]())(x => java.util.Optional.of(x))
        )
      case xyz.kd5ujc.accumulators.versioned.VersionedTrieError.CommitRewrite(version) =>
        new xyz.kd5ujc.dilf4s.error.VersionedTrieError.CommitRewrite(version)
      case xyz.kd5ujc.accumulators.versioned.VersionedTrieError.NotRetained(version) =>
        new xyz.kd5ujc.dilf4s.error.VersionedTrieError.NotRetained(version)
      case xyz.kd5ujc.accumulators.versioned.VersionedTrieError.UnknownVersion(version) =>
        new xyz.kd5ujc.dilf4s.error.VersionedTrieError.UnknownVersion(version)
      case xyz.kd5ujc.accumulators.versioned.VersionedTrieError.RootMismatch(component, expected, computed) =>
        new xyz.kd5ujc.dilf4s.error.VersionedTrieError.RootMismatch(
          rootComponent(component),
          expected.fold("none")(_.toHex),
          computed.fold("none")(_.toHex)
        )
      case xyz.kd5ujc.accumulators.versioned.VersionedTrieError.NotCovered(what) =>
        new xyz.kd5ujc.dilf4s.error.VersionedTrieError.NotCovered(what.message)
      case xyz.kd5ujc.accumulators.versioned.VersionedTrieError.Malformed(reason) =>
        new xyz.kd5ujc.dilf4s.error.VersionedTrieError.Malformed(reason.message)
      case xyz.kd5ujc.accumulators.versioned.VersionedTrieError.TooLarge(what, limit) =>
        new xyz.kd5ujc.dilf4s.error.VersionedTrieError.TooLarge(what.message, limit)
      case xyz.kd5ujc.accumulators.versioned.VersionedTrieError.TooDeep(what, depth, limit) =>
        new xyz.kd5ujc.dilf4s.error.VersionedTrieError.TooDeep(what.message, depth, limit)
      case xyz.kd5ujc.accumulators.versioned.VersionedTrieError.Store(error) =>
        new xyz.kd5ujc.dilf4s.error.VersionedTrieError.Store(storeError(error))
      case xyz.kd5ujc.accumulators.versioned.VersionedTrieError.Trie(error) =>
        new xyz.kd5ujc.dilf4s.error.VersionedTrieError.Trie(trieError(error))
    }

  def cryptoCause(e: xyz.kd5ujc.jlvm.CryptoCause): xyz.kd5ujc.dilf4s.error.CryptoCause =
    e match {
      case xyz.kd5ujc.jlvm.CryptoCause.Signing(error) =>
        new xyz.kd5ujc.dilf4s.error.CryptoCause.Signing(cryptoError(error))
      case xyz.kd5ujc.jlvm.CryptoCause.Sigma(error) => new xyz.kd5ujc.dilf4s.error.CryptoCause.Sigma(sigmaError(error))
      case xyz.kd5ujc.jlvm.CryptoCause.Zk(error)    => new xyz.kd5ujc.dilf4s.error.CryptoCause.Zk(zkError(error))
      case xyz.kd5ujc.jlvm.CryptoCause.Groth16(error) =>
        new xyz.kd5ujc.dilf4s.error.CryptoCause.Groth16(groth16Error(error))
      case xyz.kd5ujc.jlvm.CryptoCause.Vrf(error)    => new xyz.kd5ujc.dilf4s.error.CryptoCause.Vrf(vrfError(error))
      case xyz.kd5ujc.jlvm.CryptoCause.Hash(error)   => new xyz.kd5ujc.dilf4s.error.CryptoCause.Hash(hashError(error))
      case xyz.kd5ujc.jlvm.CryptoCause.Merkle(error) => new xyz.kd5ujc.dilf4s.error.CryptoCause.Merkle(merkleError(error))
      case xyz.kd5ujc.jlvm.CryptoCause.Trie(error)   => new xyz.kd5ujc.dilf4s.error.CryptoCause.Trie(trieError(error))
      case xyz.kd5ujc.jlvm.CryptoCause.Poseidon(error) =>
        new xyz.kd5ujc.dilf4s.error.CryptoCause.Poseidon(poseidonError(error))
      case xyz.kd5ujc.jlvm.CryptoCause.PoseidonMerkle(error) =>
        new xyz.kd5ujc.dilf4s.error.CryptoCause.PoseidonMerkle(poseidonMerkleError(error))
    }

  def jlvmError(e: xyz.kd5ujc.jlvm.JlvmError): xyz.kd5ujc.dilf4s.error.JlvmError =
    e match {
      case xyz.kd5ujc.jlvm.JlvmError.Malformed(_)    => new xyz.kd5ujc.dilf4s.error.JlvmError.Malformed(e.message)
      case xyz.kd5ujc.jlvm.JlvmError.Type(op, _)     => new xyz.kd5ujc.dilf4s.error.JlvmError.Type(op.wire, e.message)
      case xyz.kd5ujc.jlvm.JlvmError.Arity(op, _, _) => new xyz.kd5ujc.dilf4s.error.JlvmError.Arity(op.wire, e.message)
      case xyz.kd5ujc.jlvm.JlvmError.Arithmetic(op, _) =>
        new xyz.kd5ujc.dilf4s.error.JlvmError.Arithmetic(op.wire, e.message)
      case xyz.kd5ujc.jlvm.JlvmError.Domain(op, _) => new xyz.kd5ujc.dilf4s.error.JlvmError.Domain(op.wire, e.message)
      case xyz.kd5ujc.jlvm.JlvmError.Crypto(op, _) =>
        new xyz.kd5ujc.dilf4s.error.JlvmError.Crypto(
          op.wire,
          e.message,
          e.cause.fold(java.util.Optional.empty[xyz.kd5ujc.dilf4s.error.CryptoCause]())(x => java.util.Optional.of(cryptoCause(x)))
        )
      case xyz.kd5ujc.jlvm.JlvmError.Limit(_) => new xyz.kd5ujc.dilf4s.error.JlvmError.Limit(e.message)
      case xyz.kd5ujc.jlvm.JlvmError.OutOfGas(required, available) =>
        new xyz.kd5ujc.dilf4s.error.JlvmError.OutOfGas(required, available)
    }
}
