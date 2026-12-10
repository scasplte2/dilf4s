package xyz.kd5ujc.crypto.keys

import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.{Files, Paths}

import cats.effect.IO
import cats.syntax.all._

import xyz.kd5ujc.crypto.CryptoFixtureFailure
import xyz.kd5ujc.crypto.signing._
import xyz.kd5ujc.test.fixture

import io.circe.{ACursor, Json, parser}
import scodec.bits.{ByteVector, hex}
import weaver.SimpleIOSuite

object KeyDerivationSuite extends SimpleIOSuite {

  private val english: IO[WordList] =
    WordList.load[IO](Bip39.Language.English).flatMap(_.leftMap(CryptoFixtureFailure(_)).liftTo[IO])

  private def vectors(file: String): List[Json] =
    parser.parse(new String(Files.readAllBytes(Paths.get("docs", "test-vectors", file)), UTF_8)).flatMap(_.as[List[Json]]).toOption.get

  private def str(j: Json, path: String*): String = path.foldLeft(j.hcursor: ACursor)(_.downField(_)).as[String].toOption.get
  private def hx(j:  Json, path: String*): ByteVector = ByteVector.fromValidHex(str(j, path*))

  // ------------------------------------------------------------------ BIP-39

  /** Trezor reference vectors (passphrase "TREZOR"). */
  private val trezor = List(
    (
      hex"00000000000000000000000000000000",
      "abandon abandon abandon abandon abandon abandon abandon abandon abandon abandon abandon about",
      hex"c55257c360c07c72029aebc1b53c05ed0362ada38ead3e3e9efa3708e53495531f09a6987599d18264c1e1c92f2cf141630c7a3c4ab7c81b2f001698e7463b04"
    ),
    (
      hex"7f7f7f7f7f7f7f7f7f7f7f7f7f7f7f7f",
      "legal winner thank year wave sausage worth useful legal winner thank yellow",
      hex"2e8905819b8723fe2c1d161860e5ee1830318dbf49a83bd451cfb8440c28bd6fa457fe1296106559a3c80937a1c1069be3a3a5bd381ee6260e8d9739fce1f607"
    ),
    (
      hex"ffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffffff",
      "zoo zoo zoo zoo zoo zoo zoo zoo zoo zoo zoo zoo zoo zoo zoo zoo zoo zoo zoo zoo zoo zoo zoo vote",
      hex"dd48c104698c30cfe2b6142103248622fb7bb0ff692eebb00089b32d22484e1613912f0a5b694407be899ffd31ed3992c456cdf60f5d4564b8ba3f05a69890ad"
    )
  )

  test("BIP-39: Trezor vectors (entropy -> phrase -> entropy, seed)") {
    english.map { words =>
      trezor.foldMap {
        case (entropy, phrase, seed) =>
          val mnemonic = Bip39.toMnemonic(Secret(entropy), words)
          expect
            .same(Right(phrase), mnemonic.map(_.phrase))
            .and(expect.same(Right(Secret(entropy)), Bip39.toEntropy(phrase, words).map(_._2)))
            .and(expect.same(Right(seed), mnemonic.flatMap(m => Bip39.seed(m, "TREZOR")).map(_.bytes)))
      }
    }
  }

  /** Reference Japanese vectors: U+3000 separators, and an NFKD-sensitive passphrase. */
  private val japanesePassphrase = "㍍ガバヴァぱばぐゞちぢ十人十色"
  private val japanese = List(
    (
      hex"00000000000000000000000000000000",
      "あいこくしん　あいこくしん　あいこくしん　あいこくしん　あいこくしん　あいこくしん　あいこくしん　あいこくしん　あいこくしん　あいこくしん　あいこくしん　あおぞら",
      hex"a262d6fb6122ecf45be09c50492b31f92e9beb7d9a845987a02cefda57a15f9c467a17872029a9e92299b5cbdf306e3a0ee620245cbd508959b6cb7ca637bd55"
    ),
    (
      hex"7f7f7f7f7f7f7f7f7f7f7f7f7f7f7f7f",
      "そつう　れきだい　ほんやく　わかす　りくつ　ばいか　ろせん　やちん　そつう　れきだい　ほんやく　わかめ",
      hex"aee025cbe6ca256862f889e48110a6a382365142f7d16f2b9545285b3af64e542143a577e9c144e101a6bdca18f8d97ec3366ebf5b088b1c1af9bc31346e60d9"
    ),
    (
      hex"000000000000000000000000000000000000000000000000",
      "あいこくしん　あいこくしん　あいこくしん　あいこくしん　あいこくしん　あいこくしん　あいこくしん　あいこくしん　あいこくしん　あいこくしん　あいこくしん　あいこくしん　あいこくしん　あいこくしん　あいこくしん　あいこくしん　あいこくしん　あらいぐま",
      hex"d99e8f1ce2d4288d30b9c815ae981edd923c01aa4ffdc5dee1ab5fe0d4a3e13966023324d119105aff266dac32e5cd11431eeca23bbd7202ff423f30d6776d69"
    )
  )

  test("BIP-39: Japanese vectors (ideographic spaces, NFKD passphrase)") {
    WordList.load[IO](Bip39.Language.Japanese).flatMap(_.leftMap(CryptoFixtureFailure(_)).liftTo[IO]).map { words =>
      def nfkd(s: String) = java.text.Normalizer.normalize(s, java.text.Normalizer.Form.NFKD)
      japanese.foldMap {
        case (entropy, phrase, seed) =>
          val mnemonic = Bip39.toMnemonic(Secret(entropy), words)
          expect
            .same(Right(phrase.split("\u3000").map(nfkd).mkString("\u3000")), mnemonic.map(_.phrase))
            .and(expect.same(Right(Secret(entropy)), Bip39.toEntropy(phrase, words).map(_._2)))
            .and(
              expect
                .same(Right(seed), Bip39.toEntropy(phrase, words).flatMap { case (m, _) => Bip39.seed(m, japanesePassphrase) }.map(_.bytes))
            )
            .and(expect.same(Right(seed), mnemonic.flatMap(m => Bip39.seed(m, japanesePassphrase)).map(_.bytes)))
      }
    }
  }

  test("BIP-39: bad checksum, unknown word, wrong length and bad entropy are typed errors") {
    english.map { words =>
      expect
        .same(
          Left(KeyError.InvalidMnemonic(KeyError.MnemonicReason.Checksum)),
          Bip39.toEntropy(List.fill(12)("abandon").mkString(" "), words)
        )
        .and(
          expect.same(
            Left(KeyError.InvalidMnemonic(KeyError.MnemonicReason.UnknownWord(11))),
            Bip39.toEntropy(List.fill(11)("abandon").mkString(" ") + " abou", words)
          )
        )
        .and(
          expect.same(
            Left(KeyError.InvalidMnemonic(KeyError.MnemonicReason.WordCount(11))),
            Bip39.toEntropy(List.fill(11)("abandon").mkString(" "), words)
          )
        )
        .and(expect.same(Left(KeyError.InvalidEntropy(17)), Bip39.toMnemonic(Secret(ByteVector.fill(17)(0)), words)))
        .and(
          expect(
            Bip39
              .toEntropy("  abandon  abandon abandon abandon abandon abandon abandon abandon abandon abandon abandon   about ", words)
              .isRight,
            "whitespace is normalised"
          )
        )
    }
  }

  test("BIP-39: every bundled word list loads and round-trips") {
    Bip39.Language.all
      .traverse(l => WordList.load[IO](l).map(l -> _))
      .map(_.foldMap {
        case (l, loaded) =>
          expect(loaded.isRight, s"${l.name} loads").and(
            expect(
              loaded
                .flatMap(w => Bip39.toMnemonic(Secret(hex"7f7f7f7f7f7f7f7f7f7f7f7f7f7f7f7f"), w).flatMap(m => Bip39.toEntropy(m.phrase, w)))
                .map(_._2) == Right(Secret(hex"7f7f7f7f7f7f7f7f7f7f7f7f7f7f7f7f")),
              s"${l.name} round-trips"
            )
          )
      })
  }

  pureTest("secrets and mnemonics are redacted") {
    expect(!Secret(hex"deadbeef").toString.contains("deadbeef"))
  }

  pureTest("an extended key renders neither its key nor its chain code") {
    val keyBytes = ByteVector.fill(32)(0x5a)
    val chainCode = ByteVector.fill(32)(0xc3)
    val rendered = Ed25519.codec.signingKey(keyBytes).flatMap(ExtendedKey.from(_, chainCode)).map(_.toString)
    // every hex digit pair of either secret would be "5a" or "c3"
    expect
      .same(Right("ExtendedKey(<redacted>)"), rendered)
      .and(expect(rendered.forall(r => !r.contains("5a") && !r.contains("c3")), s"no byte of the key or the chain code: $rendered"))
  }

  // ------------------------------------------------------------------ paths

  pureTest("paths parse hardened and soft segments, and reject malformed ones") {
    expect
      .same(Right(List(0x8000002cL, 0L, 7L)), ChildIndex.path("m/44'/0/7").map(_.map(_.serialized)))
      .and(expect.same(Right(List(0x80000000L)), ChildIndex.path("m/0h").map(_.map(_.serialized))))
      .and(expect.same(Left(KeyError.InvalidPath(KeyError.PathReason.MissingMaster)), ChildIndex.path("44'/0")))
      .and(expect.same(Left(KeyError.InvalidPath(KeyError.PathReason.Malformed(0))), ChildIndex.path("m/x")))
      .and(expect.same(Left(KeyError.InvalidPath(KeyError.PathReason.OutOfRange(0))), ChildIndex.path("m/2147483648")))
      .and(expect.same(Left(KeyError.InvalidPath(KeyError.PathReason.Malformed(0))), ChildIndex.path("m/-1")))
  }

  pureTest("paths are strict: nothing is trimmed, segments are ASCII digits, and none is empty") {
    // each of these was accepted before: Java's toLong takes a sign and non-ASCII digits, and the path was trimmed
    val refused = List(
      " m/1"     -> KeyError.PathReason.MissingMaster,
      "m/1 "     -> KeyError.PathReason.Malformed(0),
      "m/1\n"    -> KeyError.PathReason.Malformed(0),
      "m/+5"     -> KeyError.PathReason.Malformed(0),
      "m/-0"     -> KeyError.PathReason.Malformed(0),
      "m/\u0661" -> KeyError.PathReason.Malformed(0),
      "m/\uff11" -> KeyError.PathReason.Malformed(0),
      "m/"       -> KeyError.PathReason.Malformed(0),
      "m//1"     -> KeyError.PathReason.Malformed(0),
      "m/1/"     -> KeyError.PathReason.Malformed(1),
      "m/'"      -> KeyError.PathReason.Malformed(0),
      "m/h"      -> KeyError.PathReason.Malformed(0)
    )
    refused.foldMap { case (path, reason) => expect.same(Left(KeyError.InvalidPath(reason)), ChildIndex.path(path)) } |+|
    expect.same(Right(Nil), ChildIndex.path("m"))
  }

  // the vector generator takes its results from this parser, so the boundary is pinned here by hand
  pureTest("a segment has no leading zero and at most ten digits, is below 2^31, and a path has at most 255") {
    val serialized = (p: String) => ChildIndex.path(p).map(_.map(_.serialized))
    val zeros = "0" * 4096
    val accepted = List(
      "m/2147483647"     -> List(0x7fffffffL),
      "m/1000000000'"    -> List(0x80000000L + 1000000000L),
      "m/0'/10h/0"       -> List(0x80000000L, 0x8000000aL, 0L),
      s"m${"/7" * 255}"  -> List.fill(255)(7L),
      s"m${"/1'" * 255}" -> List.fill(255)(0x80000001L)
    )
    val refused: List[(String, (KeyError.PathReason, String))] = List(
      "m/2147483648'"                -> (KeyError.PathReason.OutOfRange(0), "path segment 0 is out of range"),
      "m/4294967295"                 -> (KeyError.PathReason.OutOfRange(0), "path segment 0 is out of range"),
      "m/9999999999"                 -> (KeyError.PathReason.OutOfRange(0), "path segment 0 is out of range"),
      "m/0/10000000000"              -> (KeyError.PathReason.TooManyDigits(1, 11), "path segment 1 has 11 digits, more than 10"),
      s"m/1/2/${"9" * 4096}'"        -> (KeyError.PathReason.TooManyDigits(2, 4096), "path segment 2 has 4096 digits, more than 10"),
      "m/007"                        -> (KeyError.PathReason.LeadingZero(0), "path segment 0 has a leading zero"),
      "m/00"                         -> (KeyError.PathReason.LeadingZero(0), "path segment 0 has a leading zero"),
      "m/000'"                       -> (KeyError.PathReason.LeadingZero(0), "path segment 0 has a leading zero"),
      "m/1/01h"                      -> (KeyError.PathReason.LeadingZero(1), "path segment 1 has a leading zero"),
      "m/02147483647'"               -> (KeyError.PathReason.LeadingZero(0), "path segment 0 has a leading zero"),
      s"m/${zeros}1'"                -> (KeyError.PathReason.LeadingZero(0), "path segment 0 has a leading zero"),
      s"m/${zeros}12345678901"       -> (KeyError.PathReason.LeadingZero(0), "path segment 0 has a leading zero"),
      "m/1/x9"                       -> (KeyError.PathReason.Malformed(1), "path segment 1 is malformed"),
      "m/"                           -> (KeyError.PathReason.Malformed(0), "path segment 0 is malformed"),
      s"m${"/7" * 256}"              -> (KeyError.PathReason.TooDeep, "path has more than 255 segments"),
      s"m${"/7" * 255}/x"            -> (KeyError.PathReason.TooDeep, "path has more than 255 segments"),
      s"m${"/7" * 9}/x${"/7" * 300}" -> (KeyError.PathReason.Malformed(9), "path segment 9 is malformed"),
      "44'/0"                        -> (KeyError.PathReason.MissingMaster, "path must start with m"),
      ""                             -> (KeyError.PathReason.MissingMaster, "path must start with m")
    )
    accepted.foldMap { case (p, is) => expect.same(Right(is), serialized(p)) } |+|
    refused.foldMap {
      case (p, r) => expect.same(Left(KeyError.InvalidPath(r._1)), ChildIndex.path(p)).and(expect.same(r._2, r._1.message))
    } |+|
    expect.same(PathRefusal.values.toSet, refused.map(_._2._1.refusal).toSet)
  }

  // BigInt of a million digits took about 23 s; the bound leaves room for a cold JIT on a loaded machine
  test("a million-digit segment, a million leading zeros and a million segments are refused in linear time") {
    val long = s"m/${"1" * 1000000}'"
    val padded = s"m/${"0" * 1000000}7"
    val deep = s"m${"/0" * 1000000}"
    for {
      (t, (l, p, d)) <- IO((ChildIndex.path(long), ChildIndex.path(padded), ChildIndex.path(deep))).timed
    } yield
      expect(t.toMillis < 2000, s"took ${t.toMillis} ms")
        .and(expect.same(Left(KeyError.InvalidPath(KeyError.PathReason.TooManyDigits(0, 1000000))), l))
        .and(expect.same(Left(KeyError.InvalidPath(KeyError.PathReason.LeadingZero(0))), p))
        .and(expect.same(Left(KeyError.InvalidPath(KeyError.PathReason.TooDeep)), d))
  }

  // ------------------------------------------------------------------ SLIP-10 Ed25519 (vector 1)

  pureTest("SLIP-10 Ed25519: test vector 1") {
    val seed = Secret(hex"000102030405060708090a0b0c0d0e0f")
    val m = Slip10Ed25519.derive(seed, Nil)
    val m0h = ChildIndex.path("m/0'").flatMap(Slip10Ed25519.derive(seed, _))
    expect
      .same(Right(hex"2b4be7f19ee27bbf30c667b642d5f4aa69fd169872f8fc3059c08ebae2eb19e7"), m.map(_.key.bytes))
      .and(expect.same(Right(hex"90046a93de5380a72b5e45010748567d5ea02bbf6522f979e05c0d8d8ca9fffb"), m.map(_.chainCode)))
      .and(expect.same(Right(hex"68e0fe46dfb67e368c75379acec591dad19df3cde26e63b93a8e704f1dade7a3"), m0h.map(_.key.bytes)))
      .and(expect.same(Right(hex"8b59aa11380b624e81507a27fedda59fea6d0b779a778918a2fd3590e16e9c69"), m0h.map(_.chainCode)))
      .and(
        expect.same(
          Left(KeyError.InvalidDerivation(KeyError.DerivationReason.HardenedOnly)),
          ChildIndex.path("m/0").flatMap(Slip10Ed25519.derive(seed, _))
        )
      )
  }

  // ------------------------------------------------------------------ BIP32 secp256k1 (vector 1)

  test("BIP32 secp256k1: test vector 1") {
    Secp256k1.load[IO].map { backend =>
      val bip32 = new Bip32Secp256k1(backend)
      val seed = Secret(hex"000102030405060708090a0b0c0d0e0f")
      def at(p: String) = ChildIndex.path(p).flatMap(bip32.derive(seed, _))
      expect
        .same(Right(hex"e8f32e723decf4051aefac8e2c93c9c5b214313817cdb01a1494b917c8436b35"), at("m").map(_.key.bytes))
        .and(expect.same(Right(hex"873dff81c02f525623fd1fe5167eac3a55a049de3d314bb42ee227ffed37d508"), at("m").map(_.chainCode)))
        .and(expect.same(Right(hex"edb2e14f9ee77d26dd93b4ecede8d16ed408ce149b6cd80b0715a2d911a0afea"), at("m/0'").map(_.key.bytes)))
        .and(expect.same(Right(hex"47fdacbd0f1097043b78c63c20c34ef4ed9a111d980047ad16282c7ae6236141"), at("m/0'").map(_.chainCode)))
        .and(expect.same(Right(hex"3c6cb8d0f6a264c91ea8b5030fadaa8e538b020f0a387421a12de9319dc93368"), at("m/0'/1").map(_.key.bytes)))
        .and(expect.same(Right(hex"2a7857631386ba23dacac34180dd1983734e444fdbf774041578e9b6adb37c19"), at("m/0'/1").map(_.chainCode)))
    }
  }

  test("BIP32 secp256k1: public derivation (CKDpub) matches private derivation") {
    Secp256k1.load[IO].map { backend =>
      val bip32 = new Bip32Secp256k1(backend)
      val seed = Secret(hex"000102030405060708090a0b0c0d0e0f")
      val parent = ChildIndex.path("m/0'").flatMap(bip32.derive(seed, _)).toOption.get
      val parentVk = backend.ecdsaPublicKeyOf.verifyingKey(parent.key)
      val viaPublic = ChildIndex.soft(1).flatMap(bip32.publicChild(parentVk, parent.chainCode, _))
      val viaPrivate = ChildIndex.path("m/0'/1").flatMap(bip32.derive(seed, _))
      expect
        .same(Right(hex"03501e454bf00751f24b1b489aa925215d66af2234e3891c3b21a52bedb3cd711c"), viaPublic.map(_._1.bytes))
        .and(expect.same(viaPrivate.map(k => (backend.ecdsaPublicKeyOf.verifyingKey(k.key), k.chainCode)), viaPublic))
        .and(
          expect.same(
            Left(KeyError.InvalidDerivation(KeyError.DerivationReason.PrivateKeyRequired)),
            ChildIndex.hardened(1).flatMap(bip32.publicChild(parentVk, parent.chainCode, _))
          )
        )
    }
  }

  test("BIP32 secp256k1: I_L = 0 is a valid tweak (the child is the parent's key); I_L >= n skips the index") {
    Secp256k1.load[IO].map { backend =>
      val bip32 = new Bip32Secp256k1(backend)
      val seed = Secret(hex"000102030405060708090a0b0c0d0e0f")
      val parent = ChildIndex.path("m/0'").flatMap(bip32.derive(seed, _)).toOption.get
      val parentVk = backend.ecdsaPublicKeyOf.verifyingKey(parent.key)
      val chain = ByteVector.fill(32)(0x5a)
      val zero = ByteVector.low(32) ++ chain
      val n = hex"fffffffffffffffffffffffffffffffebaaedce6af48a03bbfd25e8cd0364141"
      val child = bip32.childOf(parent, zero)
      val publicChild = bip32.publicChildOf(parentVk, zero)
      expect
        .same(Right((parent.key.bytes, chain)), child.map(k => (k.key.bytes, k.chainCode)))
        .and(expect.same(Right((parentVk, chain)), publicChild))
        .and(expect.same(Left(KeyError.InvalidDerivation(KeyError.DerivationReason.TweakOutOfRange)), bip32.childOf(parent, n ++ chain)))
        .and(
          expect
            .same(Left(KeyError.InvalidDerivation(KeyError.DerivationReason.TweakOutOfRange)), bip32.publicChildOf(parentVk, n ++ chain))
        )
        .and(expect(bip32.childOf(parent, (ByteVector.low(31) :+ 1.toByte) ++ chain).isRight, "I_L = 1 adds one"))
    }
  }

  test(
    "BIP32 secp256k1: a zero sum or an identity child is ZeroKey, keeping libsecp256k1's refusal; a hardened public child first needs its chain code"
  ) {
    Secp256k1.load[IO].map { backend =>
      val bip32 = new Bip32Secp256k1(backend)
      val seed = Secret(hex"000102030405060708090a0b0c0d0e0f")
      val parent = ChildIndex.path("m/0'").flatMap(bip32.derive(seed, _)).toOption.get
      val parentVk = backend.ecdsaPublicKeyOf.verifyingKey(parent.key)
      val chain = ByteVector.fill(32)(0x5a)
      // I_L = n - k: the private sum is zero, and the public sum P + [n - k]G the identity
      val negated =
        ByteVector((Secp256k1.Order - BigInt(1, parent.key.bytes.toArray)).mod(Secp256k1.Order).toByteArray).takeRight(32).padLeft(32)
      val zeroKey = (r: Either[KeyError, ?], operation: CryptoError.Operation) =>
        r match {
          case Left(KeyError.InvalidDerivation(KeyError.DerivationReason.ZeroKey(CryptoError.BackendFailure(op, cause)))) =>
            expect.same(operation, op).and(expect.same(classOf[fr.acinq.secp256k1.Secp256k1Exception], cause.getClass))
          case other => failure(s"expected ZeroKey caused by $operation, got $other")
        }
      val hardened = ChildIndex.hardened(0).toOption.get
      // a parent that is no point (x = 5 is on no secp256k1 point): libsecp256k1 refuses the addition, and the sum is
      // no identity, so the refusal is the backend's failure itself
      val notAPoint = VerifyingKey[Secp256k1Ecdsa](hex"02" ++ ByteVector.low(31) :+ 5.toByte)
      val notZero = bip32.publicChildOf(notAPoint, (ByteVector.low(31) :+ 1.toByte) ++ chain) match {
        case Left(KeyError.InvalidDerivation(KeyError.DerivationReason.Crypto(CryptoError.BackendFailure(op, cause)))) =>
          expect
            .same(CryptoError.Operation.PubKeyTweakAdd, op)
            .and(expect.same(classOf[fr.acinq.secp256k1.Secp256k1Exception], cause.getClass))
        case other => failure(s"expected Crypto(BackendFailure(PubKeyTweakAdd, _)), got $other")
      }
      zeroKey(bip32.childOf(parent, negated ++ chain), CryptoError.Operation.PrivKeyTweakAdd)
        .and(zeroKey(bip32.publicChildOf(parentVk, negated ++ chain), CryptoError.Operation.PubKeyTweakAdd))
        .and(notZero)
        .and(
          expect.same(
            Left(KeyError.InvalidDerivation(KeyError.DerivationReason.ChainCodeLength(31))),
            bip32.publicChild(parentVk, chain.take(31), hardened)
          )
        )
        .and(
          expect.same(
            Left(KeyError.InvalidDerivation(KeyError.DerivationReason.PrivateKeyRequired)),
            bip32.publicChild(parentVk, chain, hardened)
          )
        )
    }
  }

  test("Icarus: a passphrase is its UTF-8, so one holding a lone surrogate is refused; public derivation checks its arguments in order") {
    val entropy = Secret(hex"000102030405060708090a0b0c0d0e0f")
    val root = Ed25519Bip32.icarus(entropy).toOption.get
    val vk = Ed25519Bip32.publicKeyOf.verifyingKey(root.key)
    val hardened = ChildIndex.hardened(0).toOption.get
    val nonCanonical = VerifyingKey[Ed25519Bip32](hex"eeffffffffffffffffffffffffffffffffffffffffffffffffffffffffffff7f")
    IO.pure(
      expect
        .same(
          Left(KeyError.InvalidPassphrase(KeyError.PassphraseReason.LoneSurrogate)),
          Ed25519Bip32.icarus(entropy, "x\ud800").map(_.chainCode)
        )
        .and(expect(Ed25519Bip32.icarus(entropy, "x\ud83d\ude00").isRight, "a surrogate pair is one code point"))
        .and(
          expect.same(
            Left(KeyError.InvalidDerivation(KeyError.DerivationReason.ChainCodeLength(0))),
            Ed25519Bip32.publicChild(nonCanonical, ByteVector.empty, hardened)
          )
        )
        .and(
          expect.same(
            Left(KeyError.InvalidDerivation(KeyError.DerivationReason.PrivateKeyRequired)),
            Ed25519Bip32.publicChild(nonCanonical, root.chainCode, hardened)
          )
        )
        .and(
          expect.same(
            Left(KeyError.InvalidDerivation(KeyError.DerivationReason.NonCanonicalPoint)),
            Ed25519Bip32.publicChild(nonCanonical, root.chainCode, ChildIndex.soft(0).toOption.get)
          )
        )
        .and(expect(Ed25519Bip32.publicChild(vk, root.chainCode, ChildIndex.soft(0).toOption.get).isRight, "a canonical key derives"))
    )
  }

  test("public derivation and extended keys need a 32-byte chain code") {
    Secp256k1.load[IO].map { backend =>
      val bip32 = new Bip32Secp256k1(backend)
      val seed = Secret(hex"000102030405060708090a0b0c0d0e0f")
      val parent = ChildIndex.path("m/0'").flatMap(bip32.derive(seed, _)).toOption.get
      val parentVk = backend.ecdsaPublicKeyOf.verifyingKey(parent.key)
      val icarus = Ed25519Bip32.icarus(Secret(hex"000102030405060708090a0b0c0d0e0f")).toOption.get
      val icarusVk = Ed25519Bip32.publicKeyOf.verifyingKey(icarus.key)
      val soft = ChildIndex.soft(1).toOption.get
      List(parent.chainCode.take(31), parent.chainCode :+ 0.toByte, ByteVector.empty).foldMap { cc =>
        expect.same(
          Left(KeyError.InvalidDerivation(KeyError.DerivationReason.ChainCodeLength(cc.size))),
          bip32.publicChild(parentVk, cc, soft)
        ) |+|
        expect.same(
          Left(KeyError.InvalidDerivation(KeyError.DerivationReason.ChainCodeLength(cc.size))),
          Ed25519Bip32.publicChild(icarusVk, cc, soft)
        ) |+|
        expect.same(Left(KeyError.InvalidDerivation(KeyError.DerivationReason.ChainCodeLength(cc.size))), ExtendedKey.from(parent.key, cc))
      } |+| expect(ExtendedKey.from(parent.key, parent.chainCode).isRight, "32 bytes")
    }
  }

  test("BIP-39: generated mnemonics have the requested length and validate") {
    (english, cats.effect.std.SecureRandom.javaSecuritySecureRandom[IO]).tupled.flatMap {
      case (words, r) =>
        implicit val random: cats.effect.std.SecureRandom[IO] = r
        List(16, 20, 24, 28, 32).traverse(n => Bip39.generate[IO](n, words).map(n -> _)).flatMap { generated =>
          Bip39.generate[IO](17, words).map { bad =>
            generated.foldMap {
              case (n, m) =>
                expect.same(Right(n * 3 / 4), m.map(_.words.size)).and(expect(m.flatMap(x => Bip39.toEntropy(x.phrase, words)).isRight))
            }.and(expect.same(Left(KeyError.InvalidEntropy(17)), bad))
          }
        }
    }
  }

  // ------------------------------------------------------------------ BIP32-Ed25519

  private def extended(bytes: ByteVector): ExtendedKey[Ed25519Bip32] =
    Ed25519Bip32.codec.signingKey(bytes.take(64)).map(ExtendedKey(_, bytes.drop(64))).toOption.get

  /**
   * The BramblSc signing vectors use unclamped `kL`, which the codec rightly refuses; they exercise the signing equation
   * only. Upstream asserts only that signatures verify: vector 3's published signature is valid but was not produced by
   * the RFC 8032 nonce rule from the stated key (an independent reference computation agrees with ours), so for it we
   * check verification rather than bytes.
   */
  pureTest("BIP32-Ed25519: signing known answers (BramblSc vector file)") {
    vectors("ExtendedEd25519.json").zipWithIndex.foldMap {
      case (v, i) =>
        val sk = new SigningKey[Ed25519Bip32](hx(v, "inputs", "secretKey").take(64))
        val msg = hx(v, "inputs", "message")
        val sig = Ed25519Bip32.signer.sign(sk, msg).fixture
        val vk = Ed25519Bip32.publicKeyOf.verifyingKey(sk)
        val published = Signature[Ed25519Bip32](hx(v, "outputs", "signature"))
        expect
          .same(hx(v, "outputs", "verificationKey").take(32), vk.bytes)
          .and(expect(Ed25519Bip32.verifier.verify(vk, msg, sig), "our signature verifies"))
          .and(
            if (i == 2) expect(Ed25519Bip32.verifier.verify(vk, msg, published), "the published signature verifies")
            else expect.same(published, sig)
          )
    }
  }

  test("BIP-39: mnemonic -> entropy (BramblSc vectors)") {
    english.map { words =>
      vectors("Bip39MnemonicToEntropy.json").foldMap { v =>
        expect.same(Right(Secret(hx(v, "outputs", "entropy"))), Bip39.toEntropy(str(v, "inputs", "mnemonic"), words).map(_._2))
      }
    }
  }

  pureTest("BIP32-Ed25519: child key derivation (Brambl CKD vectors), private and public") {
    vectors("Bip32Ed25519Ckd.json").foldMap { v =>
      val root = extended(hx(v, "inputs", "rootSecretKey"))
      val path = v.hcursor
        .downField("inputs")
        .downField("path")
        .as[List[(String, Long)]]
        .toOption
        .get
        .traverse {
          case ("hard", i) => ChildIndex.hardened(i)
          case (_, i)      => ChildIndex.soft(i)
        }
        .toOption
        .get
      val child = Ed25519Bip32.derive(root, path)
      val expectedVk = hx(v, "outputs", "childVerificationKey")
      // public derivation from the deepest hardened ancestor through the trailing soft indices
      val (hard, soft) = (path.reverse.dropWhile(!_.hardened).reverse, path.reverse.takeWhile(!_.hardened).reverse)
      val viaPublic = Ed25519Bip32.derive(root, hard).flatMap { anchor =>
        soft.foldM((Ed25519Bip32.publicKeyOf.verifyingKey(anchor.key), anchor.chainCode)) {
          case ((vk, cc), i) => Ed25519Bip32.publicChild(vk, cc, i)
        }
      }
      expect
        .same(Right(hx(v, "outputs", "childSecretKey")), child.map(c => c.key.bytes ++ c.chainCode))
        .and(expect.same(Right(expectedVk), child.map(c => Ed25519Bip32.publicKeyOf.verifyingKey(c.key).bytes ++ c.chainCode)))
        .and(expect.same(Right(expectedVk), viaPublic.map { case (vk, cc) => vk.bytes ++ cc }))
    }
  }

  test("BIP32-Ed25519: Icarus master keys from mnemonics (Brambl vectors)") {
    english.map { words =>
      vectors("Bip32Ed25519Icarus.json").foldMap { v =>
        val key = Bip39.toEntropy(str(v, "inputs", "mnemonic"), words).flatMap {
          case (_, e) => Ed25519Bip32.icarus(e, str(v, "inputs", "password"))
        }
        expect.same(Right(hx(v, "outputs", "extendedEd25519")), key.map(k => k.key.bytes ++ k.chainCode))
      }
    }
  }

  test("BIP32-Ed25519: CIP-0003 Icarus reference vector") {
    english.map { words =>
      val key = Bip39
        .toEntropy("eight country switch draw meat scout mystery blade tip drift useless good keep usage title", words)
        .flatMap { case (_, e) => Ed25519Bip32.icarus(e) }
      expect.same(
        Right(
          hex"c065afd2832cd8b087c4d9ab7011f481ee1e0721e78ea5dd609f3ab3f156d245d176bd8fd4ec60b4731c3918a2a72a0226c0cd119ec35b47e4d55884667f552a23f7fdcd4a10c6cd2c7393ac61d877873e248f417634aa3d812af327ffe9d620"
        ),
        key.map(k => k.key.bytes ++ k.chainCode)
      )
    }
  }

  pureTest("BIP32-Ed25519: hardened public derivation and unclamped keys are rejected") {
    val anyVk = Ed25519Bip32.publicKeyOf.verifyingKey(extended(hx(vectors("Bip32Ed25519Ckd.json").head, "inputs", "rootSecretKey")).key)
    expect
      .same(
        Left(KeyError.InvalidDerivation(KeyError.DerivationReason.PrivateKeyRequired)),
        ChildIndex.hardened(0).flatMap(Ed25519Bip32.publicChild(anyVk, ByteVector.fill(32)(0), _))
      )
      .and(
        expect.same(
          Left(CryptoError.InvalidKey(CryptoError.KeyReason.Ed25519Bip32Scalar)),
          Ed25519Bip32.codec.signingKey(hx(vectors("ExtendedEd25519.json").head, "inputs", "secretKey").take(64))
        )
      )
  }
}
