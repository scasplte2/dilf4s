package xyz.kd5ujc.crypto

import cats.syntax.all._

import xyz.kd5ujc.core.hash.{Hasher, Sha256}
import xyz.kd5ujc.crypto.signing._
import xyz.kd5ujc.models.crypto_errors.{EcrecoverErrorKind, EcrecoverKeyFaultKind}
import xyz.kd5ujc.models.{crypto_errors => wire}

import io.circe.Json
import io.circe.syntax._
import org.bouncycastle.crypto.ec.CustomNamedCurves
import scodec.bits.{ByteVector, hex}

/** What an ecrecover row's call gives, by kind: what a row is written for, checked against what the reference gives. */
private[crypto] enum EcrecoverOutcome {
  case Recovers, NoKey
  case Refused(kind: EcrecoverErrorKind)
  case BadKey(fault: EcrecoverKeyFaultKind)
}

/**
 * The `ecrecover` section of signing_v2.json (jlvm.md section 6): recoveries from the secp256k1-ECDSA signatures of
 * [[CryptoVectors.seeds]], go-ethereum's precompile example, the signatures that recover no key, and each malformed
 * length and recovery ID; then public keys' addresses and each key fault. Every row's outcome is the reference's, and
 * each is checked against the outcome the row is written for.
 */
object EcrecoverVectors {
  import EcrecoverOutcome._

  private val curve = CustomNamedCurves.getByName("secp256k1")
  private val n: BigInt = Secp256k1.Order
  private val p: BigInt = curve.getCurve.getField.getCharacteristic

  private def be32(i:      BigInt): ByteVector = ByteVector(i.toByteArray).takeRight(32).padLeft(32)
  private def signature(r: BigInt, s: BigInt, v: Int): ByteVector = be32(r) ++ be32(s) :+ v.toByte

  private def get[A](e: Either[CryptoError, A]): A = e.leftMap(CryptoFixtureFailure(_)).toTry.get

  private def kind(e: Ecrecover.Error): EcrecoverOutcome = Ecrecover.Error.view(e) match {
    case wire.EcrecoverError.InvalidPublicKey(fault) => BadKey(fault.kind)
    case other                                       => Refused(other.kind)
  }

  private def checked(name: String, expected: EcrecoverOutcome, actual: EcrecoverOutcome): Unit =
    FixtureViolation.ensure(expected == actual, FixtureInvariant.Ecrecover(name, expected, actual))

  private def refusal(e: Ecrecover.Error): Json = Json.obj("error" -> WireJson.of(e.toCryptoError))

  private def address(a: ByteVector): Json = Json.obj("address" -> a.toHex.asJson)

  /** A recovery row: the reference's result, which must be the outcome the row is written for. */
  def recovery(name: String, digest: ByteVector, sig: ByteVector, expected: EcrecoverOutcome): Json = {
    val result = Ecrecover.recover(digest, sig)
    checked(name, expected, result.fold(kind, _.fold(NoKey)(_ => Recovers)))
    Json.obj(
      "name"      -> name.asJson,
      "digest"    -> digest.toHex.asJson,
      "signature" -> sig.toHex.asJson,
      "result"    -> result.fold(refusal, _.fold("noKey".asJson)(address))
    )
  }

  /** A public-key row: the reference's address of the key, or its refusal. */
  def publicKey(name: String, key: ByteVector, expected: EcrecoverOutcome): Json = {
    val result = Ecrecover.address(key)
    checked(name, expected, result.fold(kind, _ => Recovers))
    Json.obj("name" -> name.asJson, "publicKey" -> key.toHex.asJson, "result" -> result.fold(refusal, address))
  }

  /** The uncompressed form of a compressed key. */
  private def uncompressed(key: ByteVector): ByteVector = ByteVector.view(curve.getCurve.decodePoint(key.toArray).getEncoded(false))

  def build(secp: Secp256k1): Json = {
    val keys = CryptoVectors.seeds.map(seed => get(secp.ecdsaSeedDerivation.fromSeed(seed)))
    val message = hex"616263"
    val digest = Hasher[Sha256].digest(message).bytes

    // each key's signature over SHA-256("abc"), at both parities: exactly one recovers the signer
    val signed = keys.zipWithIndex.flatMap {
      case (kp, i) =>
        val rs = secp.ecdsaSigner.sign(kp.signing, message).bytes
        val signer = get(Ecrecover.address(kp.verifying.bytes).leftMap(_.toCryptoError))
        val recovered = List(27, 28).map(v => v -> Ecrecover.recover(digest, rs :+ v.toByte))
        FixtureViolation.ensure(
          recovered.count(_._2 == Right(Some(signer))) == 1,
          FixtureInvariant.EcrecoverSigner(i)
        )
        recovered.map { case (v, _) => recovery(s"seed $i, v = $v", digest, rs :+ v.toByte, Recovers) } ++
        List(0, 1).map(v => recovery(s"seed $i, v = $v", digest, rs :+ v.toByte, Recovers))
    }

    // go-ethereum core/vm/testdata/precompiles/ecRecover.json "ValidKey": its s is high, so it recovers nothing here;
    // its low-s twin (n - s, the other parity) recovers its address
    val gethDigest = hex"18c547e4f7b0f325ad1e56f57e26c745b09a3e503d86e00e5255ff7f715d3d1c"
    val gethR = BigInt("73b1693892219d736caba55bdb67216e485557ea6b6af75f37096c9aa6a5a75f", 16)
    val gethS = BigInt("eeb940b1d03b21e36b0e47e79769f095fe2ab855bd91e3a38756b7d75a9c4549", 16)
    val gethAddress = hex"a94f5374fce5edbc8e2a8697c15331677e6ebf0b"
    FixtureViolation.ensure(
      Ecrecover.recover(gethDigest, signature(gethR, n - gethS, 27)) == Right(Some(gethAddress)),
      FixtureInvariant.EcrecoverPrecompile
    )
    val one = be32(1)
    val gx = BigInt(curve.getG.normalize().getAffineXCoord.toBigInteger)
    val noPoint = BigInt(5)
    FixtureViolation.ensure(
      Either.catchNonFatal(curve.getCurve.decodePoint((hex"02" ++ be32(noPoint)).toArray)).isLeft,
      FixtureInvariant.MissingOffCurvePoint
    )
    val wellFormed = List(
      recovery("go-ethereum ValidKey, low-s twin", gethDigest, signature(gethR, n - gethS, 27), Recovers),
      recovery("go-ethereum ValidKey, high s", gethDigest, signature(gethR, gethS, 28), NoKey),
      recovery("s = n / 2", gethDigest, signature(gethR, n / 2, 27), Recovers),
      recovery("s = n / 2 + 1", gethDigest, signature(gethR, n / 2 + 1, 27), NoKey),
      recovery("r = 0", gethDigest, signature(0, n - gethS, 27), NoKey),
      recovery("s = 0", gethDigest, signature(gethR, 0, 27), NoKey),
      recovery("r = n", gethDigest, signature(n, n - gethS, 27), NoKey),
      recovery("s = n", gethDigest, signature(gethR, n, 27), NoKey),
      recovery("r = p - 1", gethDigest, signature(p - 1, n - gethS, 27), NoKey),
      recovery("r is no point's x", gethDigest, signature(noPoint, n - gethS, 28), NoKey),
      // R = G, s = 1, e = 1: s R - e G is the identity
      recovery("recovers the identity", one, signature(gx, 1, 27), NoKey),
      // the digest is reduced mod n: n + 1 recovers what 1 does
      recovery("digest n + 1", be32(n + 1), signature(gx, 1, 28), Recovers),
      recovery("digest 1", one, signature(gx, 1, 28), Recovers)
    )

    val low = signature(gethR, n - gethS, 27)
    val malformed = List(
      recovery("empty digest", ByteVector.empty, low, Refused(EcrecoverErrorKind.DigestLength)),
      recovery("31-byte digest", gethDigest.drop(1), low, Refused(EcrecoverErrorKind.DigestLength)),
      recovery("33-byte digest", gethDigest :+ 0.toByte, low, Refused(EcrecoverErrorKind.DigestLength)),
      recovery("empty signature", gethDigest, ByteVector.empty, Refused(EcrecoverErrorKind.SignatureLength)),
      recovery("64-byte signature", gethDigest, low.dropRight(1), Refused(EcrecoverErrorKind.SignatureLength)),
      recovery("66-byte signature", gethDigest, low :+ 27.toByte, Refused(EcrecoverErrorKind.SignatureLength)),
      recovery("v = 2", gethDigest, low.dropRight(1) :+ 2.toByte, Refused(EcrecoverErrorKind.InvalidRecoveryId)),
      recovery("v = 26", gethDigest, low.dropRight(1) :+ 26.toByte, Refused(EcrecoverErrorKind.InvalidRecoveryId)),
      recovery("v = 29", gethDigest, low.dropRight(1) :+ 29.toByte, Refused(EcrecoverErrorKind.InvalidRecoveryId)),
      recovery("v = 255", gethDigest, low.dropRight(1) :+ 0xff.toByte, Refused(EcrecoverErrorKind.InvalidRecoveryId)),
      // several faults: the digest's length, then the signature's, then v
      recovery("31-byte digest and 64-byte signature", gethDigest.drop(1), low.dropRight(1), Refused(EcrecoverErrorKind.DigestLength)),
      recovery("31-byte digest and v = 29", gethDigest.drop(1), low.dropRight(1) :+ 29.toByte, Refused(EcrecoverErrorKind.DigestLength)),
      recovery("66-byte signature ending in v = 29", gethDigest, low :+ 29.toByte, Refused(EcrecoverErrorKind.SignatureLength))
    )

    val compressed = keys.map(_.verifying.bytes)
    val g = ByteVector.view(curve.getG.getEncoded(true))
    val gFull = ByteVector.view(curve.getG.getEncoded(false))
    val offCurve = gFull.dropRight(32) ++ be32(BigInt(1, gFull.takeRight(32).toArray) + 1)
    val publicKeys =
      (g :: compressed).zipWithIndex.flatMap {
        case (k, i) =>
          val name = if (i == 0) "G" else s"seed ${i - 1}"
          List(
            publicKey(s"$name, compressed", k, Recovers),
            publicKey(s"$name, uncompressed", uncompressed(k), Recovers)
          )
      } ++ List(
        publicKey("empty", ByteVector.empty, BadKey(EcrecoverKeyFaultKind.Length)),
        publicKey("SEC1 identity 00", hex"00", BadKey(EcrecoverKeyFaultKind.Length)),
        publicKey("32 bytes", g.drop(1), BadKey(EcrecoverKeyFaultKind.Length)),
        publicKey("34 bytes", g :+ 0.toByte, BadKey(EcrecoverKeyFaultKind.Length)),
        publicKey("64 bytes", gFull.drop(1), BadKey(EcrecoverKeyFaultKind.Length)),
        publicKey("66 bytes", gFull :+ 0.toByte, BadKey(EcrecoverKeyFaultKind.Length))
      ) ++ List(0x00, 0x01, 0x04, 0x05, 0x06, 0x07).map { tag =>
        publicKey(f"33 bytes tagged $tag%02x", ByteVector(tag.toByte) ++ g.drop(1), BadKey(EcrecoverKeyFaultKind.Prefix))
      } ++ List(0x00, 0x02, 0x03, 0x05, 0x06, 0x07).map { tag =>
        publicKey(f"65 bytes tagged $tag%02x", ByteVector(tag.toByte) ++ gFull.drop(1), BadKey(EcrecoverKeyFaultKind.Prefix))
      } ++ List(
        publicKey("compressed, x of no point", hex"02" ++ be32(noPoint), BadKey(EcrecoverKeyFaultKind.NotOnCurve)),
        publicKey("compressed, x = p", hex"03" ++ be32(p), BadKey(EcrecoverKeyFaultKind.NotOnCurve)),
        publicKey("uncompressed, G with y + 1", offCurve, BadKey(EcrecoverKeyFaultKind.NotOnCurve)),
        publicKey("uncompressed, (0, 0)", hex"04" ++ ByteVector.low(64), BadKey(EcrecoverKeyFaultKind.NotOnCurve)),
        publicKey("uncompressed, x = p", hex"04" ++ be32(p) ++ gFull.takeRight(32), BadKey(EcrecoverKeyFaultKind.NotOnCurve))
      )

    Json.obj("recoveries" -> (signed ++ wellFormed ++ malformed).asJson, "publicKeys" -> publicKeys.asJson)
  }
}
