package xyz.kd5ujc.crypto.signing

import java.nio.charset.StandardCharsets.UTF_8

import cats.Show
import cats.effect.{IO, Resource}
import cats.syntax.all._

import xyz.kd5ujc.core.hash.{Hasher, Keccak256}

import fr.acinq.secp256k1.{Secp256k1 => Native}
import org.scalacheck.Gen
import scodec.bits.{ByteVector, hex}
import weaver.scalacheck.Checkers
import weaver.{Expectations, IOSuite}

/** `ecrecover` (BouncyCastle) against known Ethereum answers, and against libsecp256k1's own recovery. */
object EcrecoverSuite extends IOSuite with Checkers {

  /** libsecp256k1 is loaded once for the suite, as an effect, rather than while the suite object initialises. */
  type Res = Native
  def sharedResource: Resource[IO, Native] = Resource.eval(IO(Native.get()))

  /** A test that needs libsecp256k1, run inside IO so a failure stays in the test. */
  private def nativeTest(name: String)(body: Native ?=> Expectations): Unit = test(name)(native => IO(body(using native)))

  private val N = BigInt("fffffffffffffffffffffffffffffffebaaedce6af48a03bbfd25e8cd0364141", 16)

  private def be32(i: BigInt): ByteVector = ByteVector(i.toByteArray).takeRight(32).padLeft(32)
  private def address(key: BigInt)(using native: Native): ByteVector =
    Ecrecover.address(ByteVector.view(native.pubkeyCreate(be32(key).toArray))).toOption.get

  /** libsecp256k1's recovery, as an address; its failures are None. */
  private def reference(digest: ByteVector, sig64: ByteVector, recid: Int)(using native: Native): Option[ByteVector] =
    Either
      .catchNonFatal(native.ecdsaRecover(sig64.toArray, digest.toArray, recid))
      .toOption
      .flatMap(pk => Ecrecover.address(ByteVector.view(pk)).toOption)

  private val scalar: Gen[BigInt] = Gen.listOfN(32, Gen.choose(Byte.MinValue, Byte.MaxValue)).map(b => BigInt(1, b.toArray).mod(N - 1) + 1)
  private val digest: Gen[ByteVector] = Gen.listOfN(32, Gen.choose(Byte.MinValue, Byte.MaxValue)).map(b => ByteVector(b))

  private given Show[(BigInt, ByteVector)] = Show.fromToString
  private given Show[(BigInt, BigInt, ByteVector)] = Show.fromToString

  pureTest("Keccak-256 known answers (Ethereum's padding, not SHA3-256's)") {
    expect
      .same(hex"c5d2460186f7233c927e7db2dcc703c0e500b653ca82273b7bfad8045d85a470", Hasher[Keccak256].digest(ByteVector.empty).bytes)
      .and(
        expect.same(
          hex"4e03657aea45a94fc7d47ba826c8d667c0d1e6e33a64a036ec44f58fa12d6c45",
          Hasher[Keccak256].digest(ByteVector("abc".getBytes(UTF_8))).bytes
        )
      )
  }

  nativeTest("addresses of private keys 1 and 2, as every Ethereum tool derives them") {
    expect
      .same(hex"7e5f4552091a69125d5dfcb7b8c2659029395bdf", address(1))
      .and(expect.same(hex"2b5ad5c4795c026514f8317c7a215e218dccd6cf", address(2)))
  }

  test("a libsecp256k1 signature recovers its signer under one v, and v = 0/1 reads as 27/28") { native =>
    given Native = native
    forall(Gen.zip(scalar, digest)) {
      case (key, d) =>
        val sig = ByteVector.view(Signer.sign(key, d))
        val by = List(27, 28, 0, 1).map(v => Ecrecover.recover(d, sig :+ v.toByte))
        val signer = address(key)
        expect(by.take(2).count(_ == Right(Some(signer))) == 1, s"exactly one of v = 27, 28 gives the signer: $by")
          .and(expect.same(by.take(2), by.drop(2)))
    }
  }

  test("recovery agrees with libsecp256k1's for any low-s r and s, including r that is no point's x") { native =>
    given Native = native
    forall(Gen.zip(scalar, scalar.map(s => if (s > N / 2) N - s else s), digest)) {
      case (r, s, d) =>
        val sig64 = be32(r) ++ be32(s)
        List(0, 1).foldLeft(success) { (acc, recid) =>
          acc.and(expect.same(Right(reference(d, sig64, recid)), Ecrecover.recover(d, sig64 :+ (27 + recid).toByte)))
        }
    }
  }

  nativeTest("high s (EIP-2), and r or s zero or not below the order, recover nothing") {
    val d = hex"ce0677bb30baa8cf067c88db9811f4333d131bf8bcf12fe7065d211dce971008"
    val sig = ByteVector.view(Signer.sign(BigInt(7), d))
    val r = BigInt(1, sig.take(32).toArray)
    val s = BigInt(1, sig.drop(32).toArray)
    def recover(r: BigInt, s: BigInt) = List(27, 28).map(v => Ecrecover.recover(d, be32(r) ++ be32(s) :+ v.toByte))
    expect(recover(r, s).contains(Right(Some(address(7)))), "the low-s signature recovers")
      .and(expect.same(List(Right(None), Right(None)), recover(r, N - s)))
      .and(expect.same(List(Right(None), Right(None)), recover(BigInt(0), s)))
      .and(expect.same(List(Right(None), Right(None)), recover(r, BigInt(0))))
      .and(expect.same(List(Right(None), Right(None)), recover(N, s)))
  }

  pureTest("wrong sizes and other v values are malformed") {
    val d = ByteVector.fill(32)(1)
    val sig = ByteVector.fill(64)(1)
    val sizes = expect
      .same(
        Left(Ecrecover.Error.DigestLength(31)),
        Ecrecover.recover(d.drop(1), sig :+ 27.toByte)
      )
      .and(
        expect.same(
          Left(Ecrecover.Error.SignatureLength(64)),
          Ecrecover.recover(d, sig)
        )
      )
    List(2, 26, 29, 35, 255).foldLeft(sizes) { (checked, v) =>
      checked.and(
        expect.same(
          Left(Ecrecover.Error.InvalidRecoveryId(v)),
          Ecrecover.recover(d, sig :+ v.toByte)
        )
      )
    }
  }

  private val gx = hex"79be667ef9dcbbac55a06295ce870b07029bfcdb2dce28d959f2815b16f81798"
  private val gy = hex"483ada7726a3c4655da4fbfc0e1108a8fd17b448a68554199c47d08ffb10d4b8"

  /** `p - gy`: the odd y of the generator's twin. */
  private val negGy = hex"b7c52588d95c3b9aa25b0403f1eef75702e84bb7597aabe663b82f6f04ef2777"
  private val fieldPrime = hex"fffffffffffffffffffffffffffffffffffffffffffffffffffffffefffffc2f"
  private def word(last:  Int): ByteVector = ByteVector.fill(31)(0) :+ last.toByte
  private def tagged(tag: Int, rest: ByteVector*): ByteVector = rest.foldLeft(ByteVector(tag.toByte))(_ ++ _)

  private def refusedFor(key: ByteVector, fault: Ecrecover.KeyFault): Expectations =
    expect.same(Left(Ecrecover.Error.InvalidPublicKey(fault)), Ecrecover.address(key))

  pureTest("an address is of a 33-byte 02/03 key or a 65-byte 04 key") {
    val generator = hex"7e5f4552091a69125d5dfcb7b8c2659029395bdf"
    val oddTwin = hex"80c0dbf239224071c59dd8970ab9d542e3414ab2"
    expect
      .same(Right(generator), Ecrecover.address(tagged(2, gx)))
      .and(expect.same(Right(generator), Ecrecover.address(tagged(4, gx, gy))))
      // the generator's odd-y twin is another key
      .and(expect.same(Right(oddTwin), Ecrecover.address(tagged(3, gx))))
      .and(expect.same(Right(oddTwin), Ecrecover.address(tagged(4, gx, negGy))))
  }

  pureTest("a key of another width is refused by its length, whatever its first byte") {
    import Ecrecover.KeyFault.Length
    List(
      ByteVector.empty,
      // SEC1's identity, which BouncyCastle's decoder reads
      hex"00",
      tagged(2, gx.drop(1)),
      tagged(2, gx, hex"00"),
      tagged(4, gx, gy.drop(1)),
      tagged(4, gx, gy, hex"00")
    ).foldMap(key => refusedFor(key, Length(key.size)))
  }

  pureTest("the identity's tag, the hybrid and compact forms, and a tag at the other form's width, are refused by their tag") {
    import Ecrecover.KeyFault.Prefix
    List(
      // the identity's tag at a key's width
      ByteVector.fill(33)(0),
      ByteVector.fill(65)(0),
      tagged(0, gx),
      tagged(0, gx, gy),
      // X9.62's hybrid forms, each tag with the y of its parity (which BouncyCastle's decoder reads) and with the other
      tagged(6, gx, gy),
      tagged(7, gx, negGy),
      tagged(6, gx, negGy),
      tagged(7, gx, gy),
      // the compact form of RustCrypto's sec1 crate, which the Rust implementation refuses too (parity.md GAP-24, closed)
      tagged(5, gx),
      tagged(4, gx),
      tagged(2, gx, gy),
      tagged(3, gx, gy)
    ).foldMap(key => refusedFor(key, Prefix(key(0) & 0xff, key.size)))
  }

  pureTest("a well-formed key that is no point of the curve keeps the decoder's cause") {
    List(
      // x not below p; x = 5, no point's x-coordinate; a y that is not the point's; the identity as coordinates
      tagged(2, fieldPrime),
      tagged(4, fieldPrime, gy),
      tagged(2, word(5)),
      tagged(4, gx, word(1)),
      tagged(4, ByteVector.fill(64)(0))
    ).foldMap { key =>
      Ecrecover.address(key) match {
        case Left(Ecrecover.Error.InvalidPublicKey(Ecrecover.KeyFault.NotOnCurve(cause))) =>
          expect.same(classOf[IllegalArgumentException], cause.getClass)
        case other => failure(s"${key.toHex}: expected a point refusal with the decoder's cause, got $other")
      }
    }
  }

  pureTest("the shared secp256k1 order is SEC 2's n and BouncyCastle's curve order") {
    val bouncyCastle = BigInt(org.bouncycastle.crypto.ec.CustomNamedCurves.getByName("secp256k1").getN)
    expect.same(N, Secp256k1.Order).and(expect.same(bouncyCastle, Secp256k1.Order))
  }

  /** libsecp256k1 signs with RFC 6979 nonces and low s. */
  private object Signer {
    def sign(key: BigInt, digest: ByteVector)(using native: Native): Array[Byte] =
      Secp256k1.Ffi.signRfc6979(native, digest.toArray, be32(key).toArray)
  }
}
