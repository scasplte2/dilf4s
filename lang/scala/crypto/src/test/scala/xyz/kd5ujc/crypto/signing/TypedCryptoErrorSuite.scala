package xyz.kd5ujc.crypto.signing

import scala.compiletime.testing.{ErrorKind, typeCheckErrors}
import scala.compiletime.{erasedValue, summonFrom}
import scala.deriving.Mirror

import xyz.kd5ujc.crypto.kes.KesError
import xyz.kd5ujc.crypto.keys.{Bip39, KeyError}
import xyz.kd5ujc.crypto.vrf.{Vrf, VrfError}
import xyz.kd5ujc.crypto.zk.{Bn254Engine, Groth16Error, ZkError}

import weaver.FunSuite

object TypedCryptoErrorSuite extends FunSuite {
  private inline def typedField[T]: Boolean = inline erasedValue[T] match {
    case _: String                     => false
    case _: Int | _: Long | _: Boolean => true
    // A foreign cause is a field of type Throwable itself; an exception type of our own is a product and is traversed.
    case _: Throwable =>
      summonFrom {
        case _: (T =:= Throwable)   => true
        case m: Mirror.ProductOf[T] => typedFields[m.MirroredElemTypes]
        case _                      => false
      }
    // Each owned sum is checked separately below to stay within compiler inline depth.
    case _: CryptoError | _: CryptoError.BackendFailure | _: CryptoError.Subject | _: CryptoError.Scheme                    => true
    case _: CryptoError.Operation | _: CryptoError.DecodeFailure | _: CryptoError.EncodingReason | _: CryptoError.KeyReason => true
    case _: KeyError.MnemonicReason | _: KeyError.WordListReason | _: KeyError.PassphraseReason                             => true
    case _: KeyError.DerivationReason | _: KeyError.PathReason | _: Ecrecover.Error | _: Bip39.Language                     => true
    case _: ZkError | _: ZkError.MalformedReason | _: ZkError.PointReason | _: ZkError.Group                                => true
    case _: ZkError.Encoding | _: ZkError.Coordinate | _: Groth16Error | _: Groth16Error.MalformedReason                    => true
    case _: ZkError.Operation                                                                                               => true
    case _: Groth16Error.InvalidReason | _: Groth16Error.Framing | _: Groth16Error.Subject | _: Groth16Error.ProofPoint     => true
    case _: Groth16Error.ProofCoordinate | _: VrfError | _: VrfError.Subject | _: VrfError.HashToCurveReason                => true
    case _: Vrf.Suite | _: KesError | _: KesError.MalformedReason | _: KesError.Subject                                     => true
    case _: KesError.Inconsistency | _: KesError.TreeRole | _: Ecrecover.KeyFault                                           => true
    case _: Option[t]                                                                                                       => typedField[t]
    case _: Vector[t]                                                                                                       => typedField[t]
    case _: List[t]                                                                                                         => typedField[t]
    case _: Map[k, v] => typedField[k] && typedField[v]
    case _ =>
      summonFrom {
        case m: Mirror.ProductOf[T] => typedFields[m.MirroredElemTypes]
        case m: Mirror.SumOf[T]     => typedCases[m.MirroredElemTypes]
        case _                      => false
      }
  }

  private inline def typedFields[T <: Tuple]: Boolean = inline erasedValue[T] match {
    case _: EmptyTuple => true
    case _: (h *: t)   => typedField[h] && typedFields[t]
  }

  private inline def typedProduct[T]: Boolean = summonFrom {
    case m: Mirror.ProductOf[T] => typedFields[m.MirroredElemTypes]
  }

  private inline def typedCases[T <: Tuple]: Boolean = inline erasedValue[T] match {
    case _: EmptyTuple              => true
    case _: (a *: b *: c *: d *: t) => typedProduct[a] && typedProduct[b] && typedProduct[c] && typedProduct[d] && typedCases[t]
    case _: (h *: t)                => typedProduct[h] && typedCases[t]
  }

  private inline def typedPayloads[T](using m: Mirror.SumOf[T]): Boolean = typedCases[m.MirroredElemTypes]

  test("payload checks reject strings, including strings inside containers") {
    expect
      .same(false, typedFields[String *: EmptyTuple])
      .and(expect.same(false, typedFields[Option[String] *: EmptyTuple]))
      .and(expect.same(false, typedFields[List[String] *: EmptyTuple]))
      .and(expect.same(false, typedFields[Vector[String] *: EmptyTuple]))
      .and(expect.same(false, typedFields[Map[Int, String] *: EmptyTuple]))
      .and(expect.same(false, typedFields[(Int, String) *: EmptyTuple]))
      .and(expect.same(false, typedFields[Any *: EmptyTuple]))
      .and(expect.same(true, typedFields[Long *: Int *: EmptyTuple]))
  }

  /** An exception that is a string in disguise: what a cause slot must not admit. */
  final case class Wrapped(reason: String) extends RuntimeException(reason)

  test("payload checks admit a foreign cause only as Throwable itself, and inspect exception products") {
    expect
      .same(true, typedFields[Throwable *: EmptyTuple])
      .and(expect.same(false, typedFields[Wrapped *: EmptyTuple]))
      .and(expect.same(false, typedFields[Option[Wrapped] *: EmptyTuple]))
      .and(expect.same(false, typedFields[IllegalStateException *: EmptyTuple]))
  }

  test("signing and key errors have no string payloads, including nested causes") {
    expect(typedPayloads[CryptoError], "CryptoError payloads must be typed")
      .and(expect(typedPayloads[KeyError], "KeyError payloads must be typed"))
      .and(expect(typedPayloads[Ecrecover.Error], "Ecrecover's refusals are typed"))
      .and(expect(typedPayloads[Ecrecover.KeyFault], "a key's fault is sizes, or its decoder cause"))
      .and(expect(typedPayloads[Bip39.Language], "word-list languages are closed cases"))
      .and(expect(typedPayloads[CryptoError.Subject], "subjects are typed"))
      .and(expect(typedPayloads[CryptoError.Scheme], "schemes are typed"))
      .and(expect(typedPayloads[CryptoError.Operation], "backend operations are typed"))
      .and(expect(typedPayloads[CryptoError.DecodeFailure], "decoder failures retain causes"))
      .and(expect(typedPayloads[CryptoError.EncodingReason], "encoding reasons are typed"))
      .and(expect(typedPayloads[CryptoError.KeyReason], "key reasons are typed"))
      .and(expect(typedPayloads[KeyError.MnemonicReason], "mnemonic reasons are typed"))
      .and(expect(typedPayloads[KeyError.WordListReason], "word list reasons are typed"))
      .and(expect(typedPayloads[KeyError.PassphraseReason], "passphrase reasons are typed"))
      .and(expect(typedPayloads[KeyError.DerivationReason], "derivation reasons retain causes"))
      .and(expect(typedPayloads[KeyError.PathReason], "path reasons are typed"))
  }

  test("VRF, KES, BN254 and Groth16 errors have no string payloads, including nested reasons") {
    expect(typedPayloads[ZkError], "ZkError payloads must be typed")
      .and(expect(typedPayloads[ZkError.MalformedReason], "BN254 malformed reasons retain typed widths, coordinates and causes"))
      .and(expect(typedPayloads[ZkError.PointReason], "BN254 point reasons are typed"))
      .and(expect(typedPayloads[ZkError.Group], "groups are closed cases"))
      .and(expect(typedPayloads[ZkError.Encoding], "encodings are closed cases"))
      .and(expect(typedPayloads[ZkError.Coordinate], "coordinates are closed cases"))
      .and(expect(typedPayloads[ZkError.Operation], "engine operations are closed cases"))
      .and(expect(typedPayloads[Groth16Error], "Groth16Error payloads must be typed"))
      .and(expect(typedPayloads[Groth16Error.MalformedReason], "Groth16 malformed reasons retain the BN254 reason"))
      .and(expect(typedPayloads[Groth16Error.InvalidReason], "Groth16 invalid reasons retain the BN254 reason"))
      .and(expect(typedPayloads[Groth16Error.Framing], "SP1 framing checks are closed cases"))
      .and(expect(typedPayloads[Groth16Error.Subject], "Groth16 subjects are closed cases"))
      .and(expect(typedPayloads[Groth16Error.ProofPoint], "proof points are closed cases"))
      .and(expect(typedPayloads[Groth16Error.ProofCoordinate], "proof coordinates are closed cases"))
      .and(expect(typedPayloads[VrfError], "VrfError payloads must be typed"))
      .and(expect(typedPayloads[VrfError.Subject], "VRF subjects name their suite"))
      .and(expect(typedPayloads[VrfError.HashToCurveReason], "hash-to-curve reasons retain the decoder's cause"))
      .and(expect(typedPayloads[Vrf.Suite], "VRF suites are closed cases"))
      .and(expect(typedPayloads[KesError], "KesError payloads must be typed"))
      .and(expect(typedPayloads[KesError.MalformedReason], "KES malformed reasons are typed"))
      .and(expect(typedPayloads[KesError.Subject], "KES subjects are closed cases"))
      .and(expect(typedPayloads[KesError.Inconsistency], "KES inconsistencies are typed"))
      .and(expect(typedPayloads[KesError.TreeRole], "KES tree roles are closed cases"))
      .and(expect(typedProduct[Bn254Engine.GnarkUnavailable], "gnark's startup refusal has no string payload"))
  }

  test("typed constructor positive controls compile") {
    val accepted = List(
      typeCheckErrors(
        "import xyz.kd5ujc.crypto.signing.CryptoError.*; InvalidEncoding(Subject.Bip340Message, EncodingReason.Length(32, 31))"
      ),
      typeCheckErrors("import xyz.kd5ujc.crypto.signing.CryptoError.*; InvalidKey(KeyReason.ScalarRange(Scheme.P256))"),
      typeCheckErrors("import xyz.kd5ujc.crypto.signing.CryptoError.*; BackendFailure(Operation.Verify, new IllegalArgumentException())"),
      typeCheckErrors("import xyz.kd5ujc.crypto.keys.KeyError.*; InvalidEntropy(15)"),
      typeCheckErrors("import xyz.kd5ujc.crypto.keys.KeyError.*; InvalidMnemonic(MnemonicReason.Checksum)"),
      typeCheckErrors(
        "import xyz.kd5ujc.crypto.keys.*; KeyError.InvalidWordList(Bip39.Language.English, KeyError.WordListReason.Count(0))"
      ),
      typeCheckErrors("import xyz.kd5ujc.crypto.keys.KeyError.*; InvalidPassphrase(PassphraseReason.UnassignedCodePoint)"),
      typeCheckErrors("import xyz.kd5ujc.crypto.keys.KeyError.*; InvalidDerivation(DerivationReason.PrivateKeyRequired)"),
      typeCheckErrors("import xyz.kd5ujc.crypto.keys.KeyError.*; InvalidPath(PathReason.Malformed(0))")
    )
    expect.same(9, accepted.size).and(expect.same(List.empty, accepted.flatten))
  }

  test("VRF, KES, BN254 and Groth16 typed constructor positive controls compile") {
    val accepted = List(
      typeCheckErrors("import xyz.kd5ujc.crypto.zk.ZkError.*; Malformed(MalformedReason.NonCanonical(Coordinate.G1X))"),
      typeCheckErrors("import xyz.kd5ujc.crypto.zk.ZkError.*; InvalidPoint(PointReason.NotOnCurve(Group.G2))"),
      typeCheckErrors("import xyz.kd5ujc.crypto.zk.Groth16Error.*; Malformed(MalformedReason.Width(Subject.Proof, 256, 0))"),
      typeCheckErrors("import xyz.kd5ujc.crypto.zk.Groth16Error.*; InvalidProof(InvalidReason.Identity(ProofPoint.A))"),
      typeCheckErrors("import xyz.kd5ujc.crypto.zk.Groth16Error.*; Rejected(Framing.Selector)"),
      typeCheckErrors("import xyz.kd5ujc.crypto.kes.KesError.*; Malformed(MalformedReason.Width(Subject.Seed, 32, 0))"),
      typeCheckErrors("import xyz.kd5ujc.crypto.kes.KesError.*; InconsistentKey(Inconsistency.ActiveSubtree(1))"),
      typeCheckErrors("import xyz.kd5ujc.crypto.vrf.*; VrfError.Malformed(VrfError.Subject.Proof(Vrf.Suite.Tai), 80, 0)"),
      typeCheckErrors("import xyz.kd5ujc.crypto.vrf.VrfError.*; HashToCurveFailed(HashToCurveReason.CountersExhausted)")
    )
    expect.same(9, accepted.size).and(expect.same(List.empty, accepted.flatten))
  }

  test("the compiler rejects every former string constructor") {
    val rejected = List(
      2 -> typeCheckErrors("""xyz.kd5ujc.crypto.signing.CryptoError.InvalidEncoding("key", "bad")"""),
      1 -> typeCheckErrors("""xyz.kd5ujc.crypto.signing.CryptoError.InvalidKey("bad")"""),
      2 -> typeCheckErrors("""xyz.kd5ujc.crypto.signing.CryptoError.BackendFailure("verify", "bad")"""),
      1 -> typeCheckErrors("""xyz.kd5ujc.crypto.keys.KeyError.InvalidEntropy("bad")"""),
      1 -> typeCheckErrors("""xyz.kd5ujc.crypto.keys.KeyError.InvalidMnemonic("bad")"""),
      2 -> typeCheckErrors("""xyz.kd5ujc.crypto.keys.KeyError.InvalidWordList("bad", None)"""),
      1 -> typeCheckErrors("""xyz.kd5ujc.crypto.keys.KeyError.InvalidPassphrase("bad")"""),
      1 -> typeCheckErrors("""xyz.kd5ujc.crypto.keys.KeyError.InvalidDerivation("bad")"""),
      1 -> typeCheckErrors("""xyz.kd5ujc.crypto.keys.KeyError.InvalidPath("bad")""")
    )
    rejected.foldLeft(expect.same(9, rejected.size)) {
      case (acc, (count, errors)) =>
        acc.and(expect.same(List.fill(count)(ErrorKind.Typer), errors.map(_.kind)))
    }
  }

  test("the compiler rejects every former VRF, KES, BN254 and Groth16 string constructor") {
    val rejected = List(
      1 -> typeCheckErrors("""xyz.kd5ujc.crypto.zk.ZkError.Malformed("bad")"""),
      1 -> typeCheckErrors("""xyz.kd5ujc.crypto.zk.ZkError.InvalidPoint("bad")"""),
      1 -> typeCheckErrors("""xyz.kd5ujc.crypto.zk.Groth16Error.Malformed("bad")"""),
      1 -> typeCheckErrors("""xyz.kd5ujc.crypto.zk.Groth16Error.InvalidProof("bad")"""),
      1 -> typeCheckErrors("""xyz.kd5ujc.crypto.zk.Groth16Error.Rejected("bad")"""),
      1 -> typeCheckErrors("""xyz.kd5ujc.crypto.kes.KesError.Malformed("what", "bad")"""),
      1 -> typeCheckErrors("""xyz.kd5ujc.crypto.kes.KesError.InconsistentKey("bad")"""),
      3 -> typeCheckErrors("""xyz.kd5ujc.crypto.vrf.VrfError.Malformed("what", "bad")"""),
      1 -> typeCheckErrors("""xyz.kd5ujc.crypto.vrf.VrfError.HashToCurveFailed("bad")""")
    )
    rejected.foldLeft(expect.same(9, rejected.size)) {
      case (acc, (count, errors)) =>
        acc.and(expect.same(List.fill(count)(ErrorKind.Typer), errors.map(_.kind)))
    }
  }

  test("generated string error families cannot bypass native errors") {
    val rejected = List(
      typeCheckErrors("""xyz.kd5ujc.models.crypto_errors.CryptoError.InvalidKey("bad")"""),
      typeCheckErrors("""xyz.kd5ujc.models.crypto_errors.KeyError.InvalidMnemonic("bad")"""),
      typeCheckErrors("""xyz.kd5ujc.models.crypto_errors.ZkError.Malformed("bad")"""),
      typeCheckErrors("""xyz.kd5ujc.models.crypto_errors.Groth16Error.Rejected("bad")"""),
      typeCheckErrors("""xyz.kd5ujc.models.crypto_errors.KesError.InconsistentKey("bad")"""),
      typeCheckErrors("""xyz.kd5ujc.models.crypto_errors.VrfError.HashToCurveFailed("bad")""")
    )
    rejected.foldLeft(expect.same(6, rejected.size))((acc, errors) => acc.and(expect.same(List(ErrorKind.Typer), errors.map(_.kind))))
  }

  test("every generated crypto family view exists, as its native's projection") {
    // no crypto family holds text: each family's view is the target of its native's projection
    val views = List(
      typeCheckErrors(
        "summon[xyz.kd5ujc.core.canonical.WireProjection[xyz.kd5ujc.crypto.signing.CryptoError, xyz.kd5ujc.models.crypto_errors.CryptoError]]"
      ),
      typeCheckErrors(
        "summon[xyz.kd5ujc.core.canonical.WireProjection[xyz.kd5ujc.crypto.keys.KeyError, xyz.kd5ujc.models.crypto_errors.KeyError]]"
      ),
      typeCheckErrors(
        "summon[xyz.kd5ujc.core.canonical.WireProjection[xyz.kd5ujc.crypto.signing.Ecrecover.Error, xyz.kd5ujc.models.crypto_errors.EcrecoverError]]"
      ),
      typeCheckErrors(
        "summon[xyz.kd5ujc.core.canonical.WireProjection[xyz.kd5ujc.crypto.signing.Ecrecover.KeyFault, xyz.kd5ujc.models.crypto_errors.EcrecoverKeyFault]]"
      ),
      typeCheckErrors(
        "summon[xyz.kd5ujc.core.canonical.WireProjection[xyz.kd5ujc.crypto.vrf.VrfError, xyz.kd5ujc.models.crypto_errors.VrfError]]"
      ),
      typeCheckErrors(
        "summon[xyz.kd5ujc.core.canonical.WireProjection[xyz.kd5ujc.crypto.kes.KesError, xyz.kd5ujc.models.crypto_errors.KesError]]"
      ),
      typeCheckErrors(
        "summon[xyz.kd5ujc.core.canonical.WireProjection[xyz.kd5ujc.crypto.sigma.SigmaError, xyz.kd5ujc.models.crypto_errors.SigmaError]]"
      ),
      typeCheckErrors(
        "summon[xyz.kd5ujc.core.canonical.WireProjection[xyz.kd5ujc.crypto.sigma.SigmaProver.Error, xyz.kd5ujc.models.crypto_errors.SigmaProverError]]"
      ),
      typeCheckErrors(
        "summon[xyz.kd5ujc.core.canonical.WireProjection[xyz.kd5ujc.crypto.zk.ZkError, xyz.kd5ujc.models.crypto_errors.ZkError]]"
      ),
      typeCheckErrors(
        "summon[xyz.kd5ujc.core.canonical.WireProjection[xyz.kd5ujc.crypto.zk.Groth16Error, xyz.kd5ujc.models.crypto_errors.Groth16Error]]"
      )
    )
    // no view takes text where the native's typed reason is
    val textual = List(
      typeCheckErrors(
        "xyz.kd5ujc.models.crypto_errors.CryptoError.InvalidEncoding(xyz.kd5ujc.models.crypto_errors.CryptoSubject.Bip340Message, \"short\")"
      ),
      typeCheckErrors("xyz.kd5ujc.models.crypto_errors.KeyError.InvalidPath(\"tooDeep\", None, None)"),
      typeCheckErrors("xyz.kd5ujc.models.crypto_errors.VrfError.Malformed(\"key\", \"short\")"),
      typeCheckErrors("xyz.kd5ujc.models.crypto_errors.KesError.InconsistentKey(\"short leaf\")"),
      typeCheckErrors("xyz.kd5ujc.models.crypto_errors.ZkError.Malformed(\"short\")"),
      typeCheckErrors("xyz.kd5ujc.models.crypto_errors.Groth16Error.Rejected(\"wrong VK root\")")
    )
    // and the kind enums stay beside the views
    val kinds = List(
      typeCheckErrors("type Probe = xyz.kd5ujc.models.crypto_errors.ZkErrorKind"),
      typeCheckErrors("val probe = xyz.kd5ujc.models.crypto_errors.ZkErrorKind")
    )
    expect
      .same(List.fill(10)(List.empty), views)
      .and(textual.foldLeft(expect.same(6, textual.size))((acc, errors) => acc.and(expect(errors.nonEmpty, "a view takes text"))))
      .and(expect.same(List.fill(2)(List.empty), kinds))
  }
}
