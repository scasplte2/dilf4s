package xyz.kd5ujc.dilf4s;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static xyz.kd5ujc.dilf4s.V.*;

import java.io.IOException;
import java.io.InputStream;
import java.nio.charset.StandardCharsets;
import java.text.Normalizer;
import java.util.Arrays;
import java.util.List;
import java.util.stream.Collectors;
import java.util.Map;
import java.util.Optional;
import java.util.function.BiFunction;
import java.util.function.Function;
import java.util.stream.Stream;

import org.junit.jupiter.api.BeforeAll;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.function.Executable;

import xyz.kd5ujc.dilf4s.error.CryptoError;
import xyz.kd5ujc.dilf4s.error.KesError;
import xyz.kd5ujc.dilf4s.error.KeyError;
import xyz.kd5ujc.dilf4s.error.PathRefusal;
import xyz.kd5ujc.dilf4s.error.SigmaError;
import xyz.kd5ujc.dilf4s.error.TypeMismatch;
import xyz.kd5ujc.dilf4s.error.VrfError;
import xyz.kd5ujc.models.crypto_errors.CryptoErrorKind;
import xyz.kd5ujc.models.crypto_errors.KesErrorKind;
import xyz.kd5ujc.models.crypto_errors.KeyErrorKind;
import xyz.kd5ujc.models.crypto_errors.SigmaErrorKind;
import xyz.kd5ujc.models.crypto_errors.VrfErrorKind;

/**
 * The signing, VRF, KES and sigma vectors through the Java API: every row of every scheme this layer has. The
 * secp256k1 and BLS12-381 rows are counted and left out (their backends load only in an effect, see {@link Signing}).
 */
public class SigningVectorsTest {

  private static Value.Map signing;

  @BeforeAll
  static void load() throws IOException {
    signing = file("signing_v1.json");
  }

  private interface Verify {
    Result<Boolean, CryptoError> apply(byte[] key, byte[] message, byte[] signature);
  }

  private static Verify verifier(Labels.Scheme scheme) {
    final Backends b = V.backends();
    return switch (scheme) {
      case ED25519 -> Ed25519::verify;
      case ED25519_STRICT -> Ed25519::verifyStrict;
      case ED25519_LIBSODIUM -> Ed25519::verifyLibsodium;
      case P256 -> P256::verify;
      case RISTRETTO255 -> Ristretto255::verify;
      case SECP256K1 -> (k, m, s) -> Secp256k1.ecdsaVerify(b, k, m, s);
      case BIP340 -> (k, m, s) -> Secp256k1.bip340Verify(b, k, m, s);
      case TAGGED_SCHNORR -> (k, m, s) -> Secp256k1.taggedVerify(b, k, m, s);
      case BLS_POP -> (k, m, s) -> Bls.verify(b, k, m, s);
    };
  }

  private static Labels.Scheme scheme(Value.Map r) {
    return label(Labels.Scheme.values(), str(r, "scheme"));
  }

  @Test
  void verification() {
    final List<Value.Map> rows = rows(signing, "verification");
    assertEquals(676, rows.size());
    assertAll(rows.stream().map(r -> () -> {
      final String what = str(r, "scheme") + " " + str(r, "name");
      final Result<Boolean, CryptoError> got = verifier(scheme(r)).apply(hexAt(r, "verifyingKey"), hexAt(r, "message"), hexAt(r, "signature"));
      final Value result = get(r, "result");
      if (result instanceof Value.Text t) {
        assertEquals(label(Labels.Verdict.values(), t.value()).holds(), ok(got, what), what);
      } else {
        final Value.Map expected = map(result);
        final CryptoError e = err(got, what);
        assertEquals(
          new Refusal(Optional.of(label(Labels.Part.values(), str(expected, "part"))), kind(CryptoErrorKind::fromWire, str(expected, "kind"))),
          new Refusal(part(scheme(r), e), kind(CryptoErrorKind::fromWire, e.kind())),
          what
        );
      }
    }));
  }

  /**
   * The P-256 verifying keys of {@code keyDecoding} through {@code P256.checkVerifyingKey}: each is accepted or refused
   * with the row's kind. A key at {@code x = 0} is accepted under both tags.
   */
  @Test
  void p256VerifyingKeyDecoding() {
    final List<Value.Map> all = rows(signing, "keyDecoding");
    assertEquals(103, all.size());
    final List<Value.Map> rows = all.stream()
      .filter(r -> label(Labels.KeyPart.values(), str(r, "part")) == Labels.KeyPart.VERIFYING_KEY)
      .filter(r -> find(Labels.Scheme.values(), str(r, "scheme")).filter(s -> s == Labels.Scheme.P256).isPresent())
      .toList();
    assertEquals(16, rows.size());
    assertAll(rows.stream().map(r -> () -> assertEquals(
      Optional.of(label(Labels.KeyDecoding.values(), str(r, "result"))),
      decoded(P256.checkVerifyingKey(hexAt(r, "bytes"))),
      str(r, "name")
    )));
  }

  /** What a key decoder gave, by the variant it returned; none for a null argument, which no row holds. */
  private static Optional<Labels.KeyDecoding> decoded(Result<byte[], CryptoError> r) {
    return switch (r) {
      case Result.Ok<byte[], CryptoError> o -> Optional.of(Labels.KeyDecoding.ACCEPTED);
      case Result.Err<byte[], CryptoError> e -> switch (e.error()) {
        case CryptoError.InvalidEncoding x -> Optional.of(Labels.KeyDecoding.INVALID_ENCODING);
        case CryptoError.InvalidKey x -> Optional.of(Labels.KeyDecoding.INVALID_KEY);
        case CryptoError.BackendFailure x -> Optional.of(Labels.KeyDecoding.BACKEND_FAILURE);
        case TypeMismatch x -> Optional.empty();
      };
    };
  }

  /** A verification refusal: the input it names (none for one that names no input), and its kind. */
  private record Refusal(Optional<Labels.Part> part, CryptoErrorKind kind) {}

  /**
   * The input a refusal names: an encoding refusal's subject, read as this scheme's verifying key or signature (none
   * for another subject); a key refusal's, the verifying key, the only key verification takes.
   */
  private static Optional<Labels.Part> part(Labels.Scheme scheme, CryptoError e) {
    return switch (e) {
      case CryptoError.InvalidEncoding x -> switch (x.subject()) {
        case CryptoError.Subject.VerifyingKey k ->
          k.scheme() == scheme.scheme() ? Optional.of(Labels.Part.VERIFYING_KEY) : Optional.<Labels.Part>empty();
        case CryptoError.Subject.Signature g ->
          g.scheme() == scheme.scheme() ? Optional.of(Labels.Part.SIGNATURE) : Optional.<Labels.Part>empty();
        case CryptoError.Subject.SigningKey k -> Optional.<Labels.Part>empty();
        case CryptoError.Subject.Input i -> Optional.<Labels.Part>empty();
      };
      case CryptoError.InvalidKey x -> Optional.of(Labels.Part.VERIFYING_KEY);
      case CryptoError.BackendFailure x -> Optional.empty();
      case TypeMismatch x -> Optional.empty();
    };
  }

  private record Scheme(Function<byte[], Result<Signing.KeyPair, CryptoError>> fromSeed, BiFunction<byte[], byte[], Result<byte[], CryptoError>> sign) {}

  @Test
  void signing() {
    final byte[] randomness = hexAt(signing, "randomness");
    final Backends b = V.backends();
    final Function<Labels.Scheme, Scheme> schemes = scheme -> switch (scheme) {
      case ED25519 -> new Scheme(Ed25519::fromSeed, Ed25519::sign);
      case P256 -> new Scheme(P256::fromSeed, P256::sign);
      case RISTRETTO255 -> new Scheme(Ristretto255::fromSeed, (k, m) -> Ristretto255.sign(k, m, randomness));
      case SECP256K1 -> new Scheme(x -> Secp256k1.ecdsaFromSeed(b, x), (k, m) -> Secp256k1.ecdsaSign(b, k, m));
      case BIP340 -> new Scheme(x -> Secp256k1.schnorrFromSeed(b, x), (k, m) -> Secp256k1.bip340Sign(b, k, m, randomness));
      case TAGGED_SCHNORR -> new Scheme(x -> Secp256k1.schnorrFromSeed(b, x), (k, m) -> Secp256k1.taggedSign(b, k, m, randomness));
      case BLS_POP -> new Scheme(x -> Bls.fromSeed(b, x), (k, m) -> Bls.sign(b, k, m));
      // the strict and libsodium rules only verify: signing_v1.json signs nothing under them
      case ED25519_STRICT, ED25519_LIBSODIUM -> throw new MisplacedLabel("signing_v1.json's signing rows", scheme);
    };
    final List<Value.Map> rows = rows(signing, "signing");
    assertEquals(7, rows.size());
    assertAll(rows.stream().flatMap(r -> rows(r, "keys").stream().map(k -> (Executable) () -> {
      final Scheme s = schemes.apply(scheme(r));
      final Signing.KeyPair pair = ok(s.fromSeed().apply(hexAt(k, "seed")), str(r, "scheme"));
      same(hexAt(k, "signingKey"), pair.signingKey(), str(r, "scheme") + ": the signing key");
      same(hexAt(k, "verifyingKey"), pair.verifyingKey(), str(r, "scheme") + ": the verifying key");
      assertAll(rows(k, "signatures").stream().map(sig -> () ->
        same(hexAt(sig, "signature"), ok(s.sign().apply(pair.signingKey(), hexAt(sig, "message")), "sign"), str(r, "scheme") + ": a signature")));
    })));
  }

  private static Bip39.WordList english() throws IOException {
    try (InputStream in = Bip39.class.getResourceAsStream("/bip-0039/english.txt")) {
      final List<String> words = Arrays.stream(new String(in.readAllBytes(), StandardCharsets.UTF_8).split("\n"))
        .map(w -> Normalizer.normalize(w.trim(), Normalizer.Form.NFKD))
        .filter(w -> !w.isEmpty())
        .toList();
      return ok(Bip39.wordList(Bip39.Language.ENGLISH, words), "english");
    }
  }

  @Test
  void bip39() throws IOException {
    final Bip39.WordList words = english();
    final List<Value.Map> rows = rows(signing, "bip39");
    assertEquals(7, rows.size(), "bip39 rows");
    assertAll(rows.stream().map(r -> () -> {
      final Bip39.Mnemonic m = ok(Bip39.toMnemonic(hexAt(r, "entropy"), words), "mnemonic");
      assertEquals(str(r, "mnemonic"), m.phrase(), "the phrase");
      final Bip39.Decoded d = ok(Bip39.toEntropy(str(r, "mnemonic"), words), "entropy");
      same(hexAt(r, "entropy"), d.entropy(), "the entropy");
      same(hexAt(r, "seed"), ok(Bip39.seed(m, str(r, "passphrase")), "seed"), "the seed");
    }));
  }

  private static Vrf.Suite suite(String wire) {
    return Arrays.stream(Vrf.Suite.values()).filter(x -> x.wire().equals(wire)).findFirst().orElseThrow(() -> new UnknownLabel("VRF suite", wire));
  }

  private static Labels.KeyCheck check(Value.Map r) {
    return label(Labels.KeyCheck.values(), str(r, "check"));
  }

  /**
   * The word-list rows' exact refusals. The binding gives the reason only as its message, and names no separator for a
   * list refused by its size or code points.
   */
  private static final Map<String, KeyError> WORD_LIST_REFUSALS = Map.of(
    "two-words", new KeyError.InvalidWordList("english: expected 2048 words, got 2", Optional.empty()),
    "unassigned-code-point", new KeyError.InvalidWordList("english: a word holds a code point Unicode 15.0 does not assign", Optional.empty())
  );

  /** Every keyRefusals row the binding can call, each with its exact refusal kind, and the word-list rows' exact refusals. */
  @Test
  void keyRefusals() throws IOException {
    final Bip39.WordList words = english();
    final Backends b = V.backends();
    final List<Value.Map> all = rows(signing, "keyRefusals");
    assertEquals(
      Map.of(
        Labels.KeyCheck.BIP39_ENTROPY, 4L, Labels.KeyCheck.BIP39_PHRASE, 8L, Labels.KeyCheck.BIP39_SEED, 2L, Labels.KeyCheck.WORD_LIST, 2L,
        Labels.KeyCheck.SLIP10, 3L, Labels.KeyCheck.BIP32, 2L, Labels.KeyCheck.BIP32_PUBLIC, 1L, Labels.KeyCheck.ICARUS_PUBLIC, 1L
      ),
      all.stream().collect(Collectors.groupingBy(SigningVectorsTest::check, Collectors.counting())),
      "the rows of each check"
    );
    // the binding has no Icarus public-child derivation: the one such row, by name and the refusal it records
    assertEquals(
      List.of(Map.entry("hardened", kind(KeyErrorKind::fromWire, "InvalidDerivation"))),
      all.stream().filter(r -> check(r) == Labels.KeyCheck.ICARUS_PUBLIC).map(r -> Map.entry(str(r, "name"), kind(KeyErrorKind::fromWire, str(r, "kind")))).toList(),
      "the rows left out"
    );
    // the word-list rows are exactly the named refusals, checked before any row runs and looks its refusal up by name
    assertEquals(
      WORD_LIST_REFUSALS.keySet(),
      all.stream().filter(r -> check(r) == Labels.KeyCheck.WORD_LIST).map(r -> str(r, "name")).collect(Collectors.toSet()),
      "the word-list rows"
    );
    assertAll(all.stream().filter(r -> check(r) != Labels.KeyCheck.ICARUS_PUBLIC).map(r -> () -> {
      final Result<?, KeyError> got = switch (check(r)) {
        case BIP39_ENTROPY -> Bip39.toMnemonic(hexAt(r, "entropy"), words);
        case BIP39_PHRASE -> Bip39.toEntropy(str(r, "phrase"), words);
        case BIP39_SEED -> Bip39.toEntropy(str(r, "phrase"), words).flatMap(d -> Bip39.seed(d.mnemonic(), str(r, "passphrase")));
        case WORD_LIST -> Bip39.wordList(Bip39.Language.ENGLISH, items(get(r, "words")).stream().map(V::text).toList());
        case SLIP10 -> Signing.path(str(r, "path")).flatMap(p -> Signing.slip10Ed25519(hexAt(r, "seed"), p));
        case BIP32 -> Signing.path(str(r, "path")).flatMap(p -> Secp256k1.bip32(b, hexAt(r, "seed"), p));
        case BIP32_PUBLIC -> Signing.path(str(r, "path")).flatMap(p -> {
          assertEquals(1, p.size(), str(r, "name") + ": a public child is one step");
          return Secp256k1.bip32PublicChild(b, hexAt(r, "verifyingKey"), hexAt(r, "chainCode"), p.get(0));
        });
        case ICARUS_PUBLIC -> throw new MisplacedLabel("the rows the binding calls", check(r));
      };
      assertEquals(
        Optional.of(kind(KeyErrorKind::fromWire, str(r, "kind"))),
        got.failure().map(e -> kind(KeyErrorKind::fromWire, e.kind())),
        str(r, "check") + " " + str(r, "name")
      );
      if (check(r) == Labels.KeyCheck.WORD_LIST) {
        assertEquals(Optional.of(WORD_LIST_REFUSALS.get(str(r, "name"))), got.failure(), str(r, "check") + " " + str(r, "name") + ": the refusal");
      }
    }));
    // a lone surrogate, which JSON vectors cannot carry
    final Bip39.Mnemonic m = ok(Bip39.toMnemonic(new byte[16], words), "mnemonic");
    assertEquals(
      Optional.of(kind(KeyErrorKind::fromWire, "InvalidPassphrase")),
      Bip39.seed(m, "dilf4s\ud800").failure().map(e -> kind(KeyErrorKind::fromWire, e.kind())),
      "a lone surrogate"
    );
  }

  /** Icarus's secret, PBKDF2-HMAC-SHA512(passphrase, entropy, 4096, 96), by BouncyCastle's generator (the caller's part). */
  static byte[] icarusSecret(byte[] entropy, String passphrase) {
    final org.bouncycastle.crypto.generators.PKCS5S2ParametersGenerator g =
      new org.bouncycastle.crypto.generators.PKCS5S2ParametersGenerator(new org.bouncycastle.crypto.digests.SHA512Digest());
    g.init(passphrase.getBytes(StandardCharsets.UTF_8), entropy, 4096);
    return ((org.bouncycastle.crypto.params.KeyParameter) g.generateDerivedParameters(96 * 8)).getKey();
  }

  @Test
  void derivation() {
    final Value.Map slip = map(get(signing, "slip10Ed25519"));
    final Signing.ExtendedKey child = ok(Signing.slip10Ed25519(hexAt(slip, "seed"), ok(Signing.path(str(slip, "path")), "path")), "slip10");
    final Value.Map expected = map(get(slip, "child"));
    same(hexAt(expected, "key"), child.key(), "SLIP-10 child key");
    same(hexAt(expected, "chainCode"), child.chainCode(), "SLIP-10 child chain code");

    final Value.Map icarus = map(get(signing, "ed25519Bip32"));
    final Signing.ExtendedKey root = ok(Icarus.root(icarusSecret(hexAt(icarus, "entropy"), str(icarus, "passphrase"))), "icarus root");
    same(hexAt(map(get(icarus, "root")), "key"), root.key(), "Icarus root key");
    final Signing.ExtendedKey account = ok(Icarus.derive(root, ok(Signing.path(str(icarus, "accountPath")), "path")), "account");
    same(hexAt(map(get(icarus, "account")), "key"), account.key(), "Icarus account key");
    same(hexAt(icarus, "accountVerifyingKey"), ok(Icarus.publicKey(account.key()), "pk"), "Icarus account verifying key");

    final List<Value.Map> paths = rows(signing, "paths");
    assertEquals(54, paths.size());
    assertAll(paths.stream().map(p -> () -> {
      final Value result = get(p, "result");
      final var parsed = Signing.path(str(p, "path"));
      if (result instanceof Value.Map indices) {
        final List<Long> serialized = ok(parsed, str(p, "path")).stream().map(i -> i.hardened() ? i.value() | 0x80000000L : i.value()).toList();
        assertEquals(items(get(indices, "indices")).stream().map(i -> big(i).longValueExact()).toList(), serialized, str(p, "path"));
      } else {
        final KeyError e = err(parsed, str(p, "path"));
        final PathRefusal refusal = Arrays.stream(PathRefusal.values())
          .filter(x -> x.wire().equals(text(result)))
          .findFirst()
          .orElseThrow(() -> new UnknownLabel("path refusal", text(result)));
        assertEquals(
          Optional.of(refusal),
          Optional.of(e).filter(KeyError.InvalidPath.class::isInstance).map(KeyError.InvalidPath.class::cast).map(KeyError.InvalidPath::refusal),
          str(p, "path") + ": " + e
        );
      }
    }));
  }

  @Test
  void bip32AndBlsPop() {
    final Backends b = V.backends();
    final Value.Map bip32 = map(get(signing, "bip32Secp256k1"));
    final Signing.ExtendedKey child = ok(Secp256k1.bip32(b, hexAt(bip32, "seed"), ok(Signing.path(str(bip32, "path")), "path")), "bip32");
    final Signing.ExtendedKey master = ok(Secp256k1.bip32(b, hexAt(bip32, "seed"), List.of()), "master");
    final Value.Map pub = map(get(bip32, "publicDerivation"));
    final List<Signing.ChildIndex> soft = ok(Signing.path(str(pub, "path")), "public path");
    final Signing.PublicChild derived = soft.stream().reduce(
      new Signing.PublicChild(hexAt(pub, "parentVerifyingKey"), hexAt(pub, "parentChainCode")),
      (parent, i) -> ok(Secp256k1.bip32PublicChild(b, parent.verifyingKey(), parent.chainCode(), i), "public child"),
      (x, y) -> y
    );
    final List<Value.Map> pops = rows(signing, "blsPop");
    assertAll(Stream.concat(
      Stream.of(
        () -> same(hexAt(map(get(bip32, "master")), "key"), master.key(), "the BIP-32 master key"),
        () -> same(hexAt(map(get(bip32, "master")), "chainCode"), master.chainCode(), "the BIP-32 master chain code"),
        () -> same(hexAt(map(get(bip32, "child")), "key"), child.key(), "the BIP-32 child key"),
        () -> same(hexAt(map(get(bip32, "child")), "chainCode"), child.chainCode(), "the BIP-32 child chain code"),
        () -> same(hexAt(bip32, "verifyingKey"), ok(Secp256k1.ecdsaPublicKey(b, child.key()), "pk"), "the child's verifying key"),
        () -> same(hexAt(pub, "verifyingKey"), derived.verifyingKey(), "the public derivation's key"),
        () -> same(hexAt(pub, "chainCode"), derived.chainCode(), "the public derivation's chain code"),
        () -> assertEquals(3, pops.size(), "the PoP rows")
      ),
      pops.stream().map(r -> (Executable) () -> {
        same(hexAt(r, "verifyingKey"), ok(Bls.publicKey(b, hexAt(r, "signingKey")), "pk"), "the BLS verifying key");
        same(hexAt(r, "proof"), ok(Bls.popProve(b, hexAt(r, "signingKey")), "pop"), "the proof of possession");
        assertEquals(true, ok(Bls.popVerify(b, hexAt(r, "verifyingKey"), hexAt(r, "proof")), "pop verify"), "the proof verifies");
      })
    ));
  }

  @Test
  void vrf() throws IOException {
    final Value.Map vrf = file("vrf_v1.json");
    final List<Value.Map> rejections = rows(vrf, "rejections");
    assertAll(Stream.concat(
      rows(vrf, "suites").stream().flatMap(s -> rows(s, "keys").stream().flatMap(k -> rows(k, "proofs").stream().map(p -> (Executable) () -> {
        final Vrf.Suite suite = suite(str(s, "suite"));
        final Signing.KeyPair pair = ok(Vrf.fromSeed(suite, hexAt(k, "seed")), "seed");
        same(hexAt(k, "verifyingKey"), pair.verifyingKey(), "the verifying key");
        final Vrf.Proof proof = ok(Vrf.prove(suite, pair.signingKey(), hexAt(p, "alpha")), "prove");
        same(hexAt(p, "pi"), proof.pi(), "pi");
        same(hexAt(p, "beta"), proof.beta(), "beta");
        same(hexAt(p, "beta"), ok(Vrf.verify(suite, pair.verifyingKey(), hexAt(p, "alpha"), proof.pi()), "verify"), "verified beta");
      }))),
      rejections.stream().map(r -> (Executable) () -> {
        final Result<byte[], VrfError> got = Vrf.verify(suite(str(r, "suite")), hexAt(r, "verifyingKey"), hexAt(r, "alpha"), hexAt(r, "pi"));
        assertEquals(
          outcome(str(r, "result"), "valid", VrfErrorKind::fromWire),
          outcome(got, VrfError::kind, VrfErrorKind::fromWire),
          str(r, "suite") + " " + str(r, "name")
        );
      })
    ));
    assertEquals(33, rejections.size());
  }

  @Test
  void kes() throws IOException {
    final Value.Map kes = file("kes_v1.json");
    final List<Value.Map> vectors = rows(kes, "vectors");
    assertEquals(4, vectors.size());
    assertAll(vectors.stream().map(v -> () -> {
      final Kes.Construction c = construction(str(v, "construction"), map(get(v, "parameters")));
      final Kes.Key key = ok(Kes.generate(c, hexAt(v, "seed")), "generate");
      same(hexAt(v, "verifyingKey"), key.verifyingKey(), str(v, "construction") + ": the verifying key");
      assertAll(rows(v, "periods").stream().map(p -> () -> {
        final Kes.Key at = ok(Kes.load(c, hexAt(p, "key"), num(p, "period")), "load");
        final byte[] sig = ok(Kes.sign(c, at, hexAt(v, "message")), "sign");
        same(hexAt(p, "signature"), sig, str(v, "construction") + ": the signature at " + num(p, "period"));
        assertEquals(true, ok(Kes.verify(c, key.verifyingKey(), num(p, "period"), hexAt(v, "message"), sig), "verify"), "verifies");
      }));
    }));
    final List<Value.Map> refusals = rows(kes, "refusals");
    assertEquals(
      Map.of(Labels.KesCheck.PARAMETERS, 12L, Labels.KesCheck.GENERATE, 6L, Labels.KesCheck.LOAD, 18L, Labels.KesCheck.EVOLVE, 6L, Labels.KesCheck.VERIFY, 24L),
      refusals.stream().collect(Collectors.groupingBy(r -> label(Labels.KesCheck.values(), str(r, "check")), Collectors.counting())),
      "the refusal rows of each check"
    );
    assertAll(refusals.stream().map(r -> () -> {
      final Kes.Construction c = construction(str(r, "construction"), map(get(r, "parameters")));
      // a call that gives a key or a shape is accepted; a verification is accepted or rejected by its verdict
      final Result<Boolean, KesError> got = switch (label(Labels.KesCheck.values(), str(r, "check"))) {
        case PARAMETERS -> Kes.shape(c).map(x -> true);
        case GENERATE -> Kes.generate(c, hexAt(r, "seed")).map(x -> true);
        case LOAD -> Kes.load(c, hexAt(r, "key"), num(r, "period")).map(x -> true);
        case EVOLVE -> Kes.load(c, hexAt(r, "key"), num(r, "period")).flatMap(k -> Kes.evolve(c, k)).map(x -> true);
        case VERIFY -> Kes.verify(c, hexAt(r, "verifyingKey"), num(r, "period"), hexAt(r, "message"), hexAt(r, "signature"));
      };
      final String what = str(r, "check") + " " + str(r, "name");
      assertEquals(
        Labels.KesOutcome.of(str(r, "outcome")),
        got.fold(e -> new Labels.KesOutcome.Refused(kind(KesErrorKind::fromWire, e.kind())), Labels.KesOutcome.Verdict::new),
        what
      );
      // a refusal whose payload is typed, exactly: the row's period, and the construction's periods
      got.failure().ifPresent(e -> {
        switch (e) {
          case KesError.PeriodOutOfRange x -> assertEquals(new KesError.PeriodOutOfRange(num(r, "period"), periods(c)), x, what);
          case KesError.Exhausted x -> assertEquals(new KesError.Exhausted(num(r, "period")), x, what);
          // the binding gives these reasons only as text
          case KesError.Malformed x -> {}
          case KesError.InconsistentKey x -> {}
          case TypeMismatch x -> {}
        }
      });
    }));
  }

  /** A construction's periods, from its parameters: 2^height, 2^(superHeight + subHeight) or 2^depth. */
  private static long periods(Kes.Construction c) {
    return switch (c) {
      case Kes.Construction.Sum s -> 1L << s.height();
      case Kes.Construction.Product p -> 1L << (p.superHeight() + p.subHeight());
      case Kes.Construction.CardanoSum k -> 1L << k.depth();
    };
  }

  private static Kes.Construction construction(String name, Value.Map p) {
    return switch (label(Labels.KesConstruction.values(), name)) {
      case SUM -> new Kes.Construction.Sum(ok(Hashing.algorithm(str(p, "hash")), "hash"), (int) num(p, "height"));
      case PRODUCT -> new Kes.Construction.Product(ok(Hashing.algorithm(str(p, "hash")), "hash"), (int) num(p, "superHeight"), (int) num(p, "subHeight"));
      case CARDANO_SUM -> new Kes.Construction.CardanoSum((int) num(p, "depth"));
    };
  }

  @Test
  void sigma() throws IOException {
    final Value.Map refusals = file("sigma_refusals_v1.json");
    final List<Value.Map> rows = rows(refusals, "cases");
    assertEquals(20, rows.size());
    assertAll(rows.stream().map(r -> () -> {
      final Result<Boolean, SigmaError> got = Sigma.verify(cbor(str(r, "proposition")), hexAt(r, "proof"), hexAt(r, "message"));
      final Labels.SigmaOutcome actual = got.fold(
        e -> new Labels.SigmaOutcome.Refused(kind(SigmaErrorKind::fromWire, e.kind())),
        Labels.SigmaOutcome.Verdict::new
      );
      assertEquals(Labels.SigmaOutcome.of(str(r, "outcome")), actual, str(r, "name"));
    }));
  }
}
