package xyz.kd5ujc.dilf4s;

/** The labels the shared vectors write for the things these tests branch on, each read once into a typed constant. */
final class Labels {
  private Labels() {}

  /** A key-derivation check of {@code signing_v1.json} {@code keyRefusals} ({@code key-check} of signing-vectors.cddl). */
  enum KeyCheck implements V.Wire {
    BIP39_ENTROPY("bip39-entropy"),
    BIP39_PHRASE("bip39-phrase"),
    BIP39_SEED("bip39-seed"),
    WORD_LIST("word-list"),
    SLIP10("slip10"),
    BIP32("bip32"),
    BIP32_PUBLIC("bip32-public"),
    ICARUS_PUBLIC("icarus-public");

    private final String wire;

    KeyCheck(String wire) {
      this.wire = wire;
    }

    @Override
    public String wire() {
      return wire;
    }

  }

  /** A check of {@code kes_v1.json} {@code refusals}. */
  enum KesCheck implements V.Wire {
    PARAMETERS("parameters"),
    GENERATE("generate"),
    LOAD("load"),
    EVOLVE("evolve"),
    VERIFY("verify");

    private final String wire;

    KesCheck(String wire) {
      this.wire = wire;
    }

    @Override
    public String wire() {
      return wire;
    }
  }

  /** A KES construction of {@code kes_v1.json}. */
  enum KesConstruction implements V.Wire {
    SUM("dilf4s-sum"),
    PRODUCT("dilf4s-product"),
    CARDANO_SUM("cardano-sum");

    private final String wire;

    KesConstruction(String wire) {
      this.wire = wire;
    }

    @Override
    public String wire() {
      return wire;
    }
  }

  /** A Merkle proof kind of {@code merkle_v1.json} {@code malformed}. */
  enum MerkleProof implements V.Wire {
    INCLUSION("inclusion"),
    CONSISTENCY("consistency");

    private final String wire;

    MerkleProof(String wire) {
      this.wire = wire;
    }

    @Override
    public String wire() {
      return wire;
    }
  }

  /** The literal a proof vector's row writes for an outcome that is no refusal (every refusal is a map). */
  enum Accepted implements V.Wire {
    ACCEPTED("accepted");

    private final String wire;

    Accepted(String wire) {
      this.wire = wire;
    }

    @Override
    public String wire() {
      return wire;
    }
  }

  /** A check of {@code refusals_v1.json} {@code cases} ({@code refusal-check} of refusal-vectors.cddl). */
  enum RefusalCheck implements V.Wire {
    VT_VALUE("vt-value"),
    VT_CHUNK("vt-chunk"),
    VT_DELTA("vt-delta"),
    VT_PROOF("vt-proof"),
    VT_STATE("vt-state"),
    VT_HISTORICAL("vt-historical"),
    VT_REPLICA("vt-replica"),
    VT_COMMIT("vt-commit"),
    MERKLE_INCLUSION("merkle-inclusion"),
    MERKLE_CONSISTENCY("merkle-consistency"),
    TRIE_LOOKUP("trie-lookup"),
    POSEIDON_PROOF("poseidon-proof"),
    MERKLE_VERIFY("merkle-verify"),
    TRIE_VERIFY("trie-verify"),
    TRIE_PREFIX_VERIFY("trie-prefix-verify");

    private final String wire;

    RefusalCheck(String wire) {
      this.wire = wire;
    }

    @Override
    public String wire() {
      return wire;
    }
  }

  /** A check of {@code versioned_trie_v1.json} {@code versionErrors}. */
  enum VtVersionCheck implements V.Wire {
    REPLICA("replica"),
    HISTORICAL("historical");

    private final String wire;

    VtVersionCheck(String wire) {
      this.wire = wire;
    }

    @Override
    public String wire() {
      return wire;
    }
  }

  /** A versioned-trie proof kind of {@code versioned_trie_v1.json} {@code proofs}. */
  enum VtProof implements V.Wire {
    STATE("state"),
    HISTORICAL("historical"),
    VERSION("version"),
    AS_OF("asOf"),
    HEAD("head"),
    VERSIONS("versions");

    private final String wire;

    VtProof(String wire) {
      this.wire = wire;
    }

    @Override
    public String wire() {
      return wire;
    }
  }

  /** A signature's verdict in {@code signing_v1.json} {@code verification}. */
  enum Verdict implements V.Wire {
    VALID("valid"),
    INVALID("invalid");

    private final String wire;

    Verdict(String wire) {
      this.wire = wire;
    }

    @Override
    public String wire() {
      return wire;
    }

    boolean holds() {
      return switch (this) {
        case VALID -> true;
        case INVALID -> false;
      };
    }
  }

  /** A case kind of {@code sigma_v1.json}: a valid proof, or one of the ways a proof is made invalid. */
  enum SigmaCase implements V.Wire {
    VALID("valid"),
    OTHER_MESSAGE("other-message"),
    FLIPPED_RESPONSE("flipped-response"),
    FLIPPED_CHALLENGE("flipped-challenge"),
    TRAILING_BYTE("trailing-byte"),
    TRUNCATED("truncated");

    private final String wire;

    SigmaCase(String wire) {
      this.wire = wire;
    }

    @Override
    public String wire() {
      return wire;
    }

  }

  /** The words a Sigma or KES refusal row writes for a verdict. */
  enum SigmaVerdict implements V.Wire {
    ACCEPTED("accepted"),
    REJECTED("rejected");

    private final String wire;

    SigmaVerdict(String wire) {
      this.wire = wire;
    }

    @Override
    public String wire() {
      return wire;
    }

    boolean accepted() {
      return switch (this) {
        case ACCEPTED -> true;
        case REJECTED -> false;
      };
    }
  }

  /** A Sigma refusal row's outcome: a verdict, or a {@code SigmaError} kind. */
  /** A {@code kes_v1.json} refusal row's outcome: a verdict ("accepted" also for a key or shape), or a KesError kind. */
  sealed interface KesOutcome permits KesOutcome.Verdict, KesOutcome.Refused {
    record Verdict(boolean accepted) implements KesOutcome {}

    record Refused(xyz.kd5ujc.dilf4s.error.KesError.Kind kind) implements KesOutcome {}

    static KesOutcome of(String label) {
      return V.find(SigmaVerdict.values(), label)
        .<KesOutcome>map(v -> new Verdict(v.accepted()))
        .orElseGet(() -> new Refused(V.kind(V.KES_KINDS, label)));
    }
  }

  sealed interface SigmaOutcome permits SigmaOutcome.Verdict, SigmaOutcome.Refused {
    record Verdict(boolean accepted) implements SigmaOutcome {}

    record Refused(xyz.kd5ujc.dilf4s.error.SigmaError.Kind kind) implements SigmaOutcome {}

    static SigmaOutcome of(String label) {
      return V.find(SigmaVerdict.values(), label)
        .<SigmaOutcome>map(v -> new Verdict(v.accepted()))
        .orElseGet(() -> new Refused(V.kind(V.SIGMA_KINDS, label)));
    }
  }

  /** A {@code limits} row's encoding in {@code canonical_encoding_v1.json}. */
  enum LimitEncoding implements V.Wire {
    CBOR("cbor"),
    JSON("json");

    private final String wire;

    LimitEncoding(String wire) {
      this.wire = wire;
    }

    @Override
    public String wire() {
      return wire;
    }
  }

  /** A JLVM warning's kind in {@code jlvm_v1.json}. */
  enum WarningKind implements V.Wire {
    AMBIGUOUS_PATH("AmbiguousPath");

    private final String wire;

    WarningKind(String wire) {
      this.wire = wire;
    }

    @Override
    public String wire() {
      return wire;
    }
  }

  /** The {@code var} site, which is no operation. */
  enum VarSite implements V.Wire {
    VAR("var");

    private final String wire;

    VarSite(String wire) {
      this.wire = wire;
    }

    @Override
    public String wire() {
      return wire;
    }
  }

  /** A JLVM error's site: an operation, or {@code var}. */
  sealed interface Site permits Site.Op, Site.Var {
    record Op(xyz.kd5ujc.models.jlvm.JlvmOp op) implements Site {}

    record Var() implements Site {}

    static Site of(String label) {
      return V.find(VarSite.values(), label)
        .<Site>map(v -> new Var())
        .orElseGet(() -> new Op(V.kind(xyz.kd5ujc.models.jlvm.JlvmOp::fromWire, label)));
    }
  }

  /** The family a JLVM {@code Crypto} cause names, as the vectors write it ({@code jlvm-cause}, lower camel case). */
  enum CauseFamily implements V.Wire {
    SIGNING("signing"),
    SIGMA("sigma"),
    ZK("zk"),
    GROTH16("groth16"),
    VRF("vrf"),
    HASH("hash"),
    MERKLE("merkle"),
    TRIE("trie"),
    POSEIDON("poseidon"),
    POSEIDON_MERKLE("poseidonMerkle");

    private final String wire;

    CauseFamily(String wire) {
      this.wire = wire;
    }

    @Override
    public String wire() {
      return wire;
    }

    /** A kind label of this family, read into the family's kind enum. */
    Enum<?> kind(String label) {
      return switch (this) {
        case SIGNING -> V.kind(V.CRYPTO_KINDS, label);
        case SIGMA -> V.kind(V.SIGMA_KINDS, label);
        case ZK -> V.kind(V.ZK_KINDS, label);
        case GROTH16 -> V.kind(V.GROTH16_KINDS, label);
        case VRF -> V.kind(V.VRF_KINDS, label);
        case HASH -> V.kind(V.HASH_KINDS, label);
        case MERKLE -> V.kind(V.MERKLE_KINDS, label);
        case TRIE -> V.kind(V.TRIE_KINDS, label);
        case POSEIDON -> V.kind(V.POSEIDON_KINDS, label);
        case POSEIDON_MERKLE -> V.kind(V.POSEIDON_MERKLE_KINDS, label);
      };
    }
  }

  /** A JLVM {@code Crypto} error's cause, typed: its family, and the family's kind. */
  record Cause(CauseFamily family, Enum<?> kind) {}

  /** A signature scheme of {@code signing_v1.json}, by the name its rows write. */
  enum Scheme implements V.Wire {
    ED25519("Ed25519"),
    ED25519_STRICT("Ed25519-strict"),
    ED25519_LIBSODIUM("Ed25519-libsodium"),
    P256("P-256-ECDSA"),
    RISTRETTO255("ristretto255-Schnorr"),
    SECP256K1("secp256k1-ECDSA"),
    BIP340("BIP-340"),
    TAGGED_SCHNORR("secp256k1-tagged-Schnorr"),
    BLS_POP("BLS12-381-PoP");

    private final String wire;

    Scheme(String wire) {
      this.wire = wire;
    }

    @Override
    public String wire() {
      return wire;
    }

    /** The binding's typed scheme, which a {@code CryptoError.InvalidEncoding} subject names. */
    xyz.kd5ujc.dilf4s.error.CryptoError.Scheme scheme() {
      return switch (this) {
        case ED25519, ED25519_STRICT, ED25519_LIBSODIUM -> xyz.kd5ujc.dilf4s.error.CryptoError.Scheme.ED25519;
        case P256 -> xyz.kd5ujc.dilf4s.error.CryptoError.Scheme.P256;
        case RISTRETTO255 -> xyz.kd5ujc.dilf4s.error.CryptoError.Scheme.RISTRETTO255;
        case SECP256K1 -> xyz.kd5ujc.dilf4s.error.CryptoError.Scheme.SECP256K1_ECDSA;
        case BIP340 -> xyz.kd5ujc.dilf4s.error.CryptoError.Scheme.BIP340;
        case TAGGED_SCHNORR -> xyz.kd5ujc.dilf4s.error.CryptoError.Scheme.TAGGED_SCHNORR;
        case BLS_POP -> xyz.kd5ujc.dilf4s.error.CryptoError.Scheme.BLS;
      };
    }
  }

  /** The input a verification refusal names ({@code verification-part} of signing-vectors.cddl). */
  enum Part implements V.Wire {
    VERIFYING_KEY("verifyingKey"),
    MESSAGE("message"),
    SIGNATURE("signature");

    private final String wire;

    Part(String wire) {
      this.wire = wire;
    }

    @Override
    public String wire() {
      return wire;
    }
  }

  /** The key a {@code keyDecoding} row holds ({@code key-part} of signing-vectors.cddl). */
  enum KeyPart implements V.Wire {
    SIGNING_KEY("signingKey"),
    VERIFYING_KEY("verifyingKey");

    private final String wire;

    KeyPart(String wire) {
      this.wire = wire;
    }

    @Override
    public String wire() {
      return wire;
    }
  }

  /** A {@code keyDecoding} row's result ({@code key-decoding-result}): the key is accepted, or a CryptoError kind. */
  enum KeyDecoding implements V.Wire {
    ACCEPTED("accepted"),
    INVALID_ENCODING("InvalidEncoding"),
    INVALID_KEY("InvalidKey"),
    BACKEND_FAILURE("BackendFailure");

    private final String wire;

    KeyDecoding(String wire) {
      this.wire = wire;
    }

    @Override
    public String wire() {
      return wire;
    }
  }

  /** A trie lookup's text result in {@code trie_v1.json}; a present value is a map instead. */
  enum LookupText implements V.Wire {
    ABSENT("absent"),
    NOT_COVERED("notCovered");

    private final String wire;

    LookupText(String wire) {
      this.wire = wire;
    }

    @Override
    public String wire() {
      return wire;
    }
  }

  /** A trie range listing's text result in {@code trie_v1.json}; an answered range is a map instead. */
  enum RangeText implements V.Wire {
    NOT_COVERED("notCovered");

    private final String wire;

    RangeText(String wire) {
      this.wire = wire;
    }

    @Override
    public String wire() {
      return wire;
    }
  }
}
