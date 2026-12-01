package xyz.kd5ujc.dilf4s.internal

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
      case xyz.kd5ujc.core.canonical.CanonicalError.TypeMismatch(reason) => new xyz.kd5ujc.dilf4s.error.TypeMismatch(reason.message)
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
        new xyz.kd5ujc.dilf4s.error.HashError.InvalidLength(algorithm, expected, actual)
      case xyz.kd5ujc.models.hash_errors.HashError.InvalidHex(offset) => new xyz.kd5ujc.dilf4s.error.HashError.InvalidHex(offset)
      case xyz.kd5ujc.models.hash_errors.HashError.InvalidDomainTag(tag) =>
        new xyz.kd5ujc.dilf4s.error.HashError.InvalidDomainTag(preview(tag))
      case xyz.kd5ujc.models.hash_errors.HashError.InvalidExpansion(refusal, algorithm, limit) =>
        new xyz.kd5ujc.dilf4s.error.HashError.InvalidExpansion(expansionRefusal(refusal), algorithm, limit)
      case xyz.kd5ujc.models.hash_errors.HashError.UnknownAlgorithm(name) =>
        new xyz.kd5ujc.dilf4s.error.HashError.UnknownAlgorithm(preview(name))
    }

  def cryptoError(e: xyz.kd5ujc.crypto.signing.CryptoError): xyz.kd5ujc.dilf4s.error.CryptoError =
    e match {
      case xyz.kd5ujc.crypto.signing.CryptoError.InvalidEncoding(subject, reason) =>
        new xyz.kd5ujc.dilf4s.error.CryptoError.InvalidEncoding(subject.label, reason.message)
      case xyz.kd5ujc.crypto.signing.CryptoError.InvalidKey(reason) =>
        new xyz.kd5ujc.dilf4s.error.CryptoError.InvalidKey(reason.message)
      case xyz.kd5ujc.crypto.signing.CryptoError.BackendFailure(operation, cause) =>
        new xyz.kd5ujc.dilf4s.error.CryptoError.BackendFailure(operation.label, Option(cause.getMessage).getOrElse(cause.getClass.getName))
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
        new xyz.kd5ujc.dilf4s.error.VrfError.Malformed(subject.label, s"expected $expected bytes, got $actual")
      case xyz.kd5ujc.crypto.vrf.VrfError.InvalidPublicKey    => new xyz.kd5ujc.dilf4s.error.VrfError.InvalidPublicKey()
      case xyz.kd5ujc.crypto.vrf.VrfError.SmallOrderPublicKey => new xyz.kd5ujc.dilf4s.error.VrfError.SmallOrderPublicKey()
      case xyz.kd5ujc.crypto.vrf.VrfError.InvalidGamma        => new xyz.kd5ujc.dilf4s.error.VrfError.InvalidGamma()
      case xyz.kd5ujc.crypto.vrf.VrfError.NonCanonicalScalar  => new xyz.kd5ujc.dilf4s.error.VrfError.NonCanonicalScalar()
      case xyz.kd5ujc.crypto.vrf.VrfError.ChallengeMismatch   => new xyz.kd5ujc.dilf4s.error.VrfError.ChallengeMismatch()
      case xyz.kd5ujc.crypto.vrf.VrfError.KeyMismatch         => new xyz.kd5ujc.dilf4s.error.VrfError.KeyMismatch()
      case xyz.kd5ujc.crypto.vrf.VrfError.HashToCurveFailed(reason) =>
        new xyz.kd5ujc.dilf4s.error.VrfError.HashToCurveFailed(reason.message)
    }

  def kesError(e: xyz.kd5ujc.crypto.kes.KesError): xyz.kd5ujc.dilf4s.error.KesError =
    e match {
      case xyz.kd5ujc.crypto.kes.KesError.Malformed(reason) => new xyz.kd5ujc.dilf4s.error.KesError.Malformed(reason.what, reason.message)
      case xyz.kd5ujc.crypto.kes.KesError.PeriodOutOfRange(period, _, total) =>
        new xyz.kd5ujc.dilf4s.error.KesError.PeriodOutOfRange(period, total)
      case xyz.kd5ujc.crypto.kes.KesError.Exhausted(period) => new xyz.kd5ujc.dilf4s.error.KesError.Exhausted(period)
      case xyz.kd5ujc.crypto.kes.KesError.InconsistentKey(reason) =>
        new xyz.kd5ujc.dilf4s.error.KesError.InconsistentKey(reason.message)
    }

  def sigmaError(e: xyz.kd5ujc.crypto.sigma.SigmaError): xyz.kd5ujc.dilf4s.error.SigmaError =
    e match {
      case xyz.kd5ujc.crypto.sigma.SigmaError.InvalidProposition(reason) =>
        new xyz.kd5ujc.dilf4s.error.SigmaError.InvalidProposition(reason.message)
      case xyz.kd5ujc.crypto.sigma.SigmaError.InvalidPoint(what, reason) =>
        new xyz.kd5ujc.dilf4s.error.SigmaError.InvalidPoint(what.wire, reason.message)
      case xyz.kd5ujc.crypto.sigma.SigmaError.ProofLength(expected, actual) =>
        new xyz.kd5ujc.dilf4s.error.SigmaError.ProofLength(expected, actual)
      case xyz.kd5ujc.crypto.sigma.SigmaError.ResponseOutOfRange => new xyz.kd5ujc.dilf4s.error.SigmaError.ResponseOutOfRange()
    }

  def zkError(e: xyz.kd5ujc.crypto.zk.ZkError): xyz.kd5ujc.dilf4s.error.ZkError =
    e match {
      case xyz.kd5ujc.crypto.zk.ZkError.Malformed(reason)    => new xyz.kd5ujc.dilf4s.error.ZkError.Malformed(reason.message)
      case xyz.kd5ujc.crypto.zk.ZkError.InvalidPoint(reason) => new xyz.kd5ujc.dilf4s.error.ZkError.InvalidPoint(reason.message)
    }

  def groth16Error(e: xyz.kd5ujc.crypto.zk.Groth16Error): xyz.kd5ujc.dilf4s.error.Groth16Error =
    e match {
      case xyz.kd5ujc.crypto.zk.Groth16Error.Malformed(reason) => new xyz.kd5ujc.dilf4s.error.Groth16Error.Malformed(reason.message)
      case xyz.kd5ujc.crypto.zk.Groth16Error.InvalidProof(reason) =>
        new xyz.kd5ujc.dilf4s.error.Groth16Error.InvalidProof(reason.message)
      case xyz.kd5ujc.crypto.zk.Groth16Error.PairingCheckFailed => new xyz.kd5ujc.dilf4s.error.Groth16Error.PairingCheckFailed()
      case xyz.kd5ujc.crypto.zk.Groth16Error.Rejected(reason)   => new xyz.kd5ujc.dilf4s.error.Groth16Error.Rejected(reason.message)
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

  /**
   * A trusted trie root whose width is not the digest's, against a proof whose root is `computed`: it is named by its
   * length, never rendered or copied (docs/specs/conformance.md §8).
   */
  def trieRootWidth[H](length: Int, computed: xyz.kd5ujc.core.hash.Digest[H]): xyz.kd5ujc.dilf4s.error.TrieError =
    new xyz.kd5ujc.dilf4s.error.TrieError.RootMismatch(s"a root of $length bytes", computed.bytes.toHex)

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
        new xyz.kd5ujc.dilf4s.error.StoreError.Backend(operation.label, Option(cause.getMessage).getOrElse(cause.getClass.getName))
      case xyz.kd5ujc.storage.StoreError.Corrupt(reason) => new xyz.kd5ujc.dilf4s.error.StoreError.Corrupt(reason.message)
      case xyz.kd5ujc.storage.StoreError.InvalidConfig(reason) =>
        new xyz.kd5ujc.dilf4s.error.StoreError.Backend(s"configure ${reason.setting}", reason.message)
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
