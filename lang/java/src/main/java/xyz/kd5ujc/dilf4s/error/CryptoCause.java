package xyz.kd5ujc.dilf4s.error;

/** A JLVM {@code Crypto} error's cause: the refusal of the operation's library, by family and kind ({@code docs/specs/jlvm.md} section 3). */
public sealed interface CryptoCause
  permits
    CryptoCause.Signing,
    CryptoCause.Sigma,
    CryptoCause.Zk,
    CryptoCause.Groth16,
    CryptoCause.Vrf,
    CryptoCause.Hash,
    CryptoCause.Merkle,
    CryptoCause.Trie,
    CryptoCause.Poseidon,
    CryptoCause.PoseidonMerkle {

  /**
   * The kind.
   *
   * @return the kind, whose {@link Kind#wire()} is the name the schema and the vectors give it
   */
  Kind kind();

  /** {@code Signing}. */
  record Signing(CryptoError error) implements CryptoCause {
    @Override
    public Kind kind() {
      return Kind.SIGNING;
    }
  }

  /** {@code Sigma}. */
  record Sigma(SigmaError error) implements CryptoCause {
    @Override
    public Kind kind() {
      return Kind.SIGMA;
    }
  }

  /** {@code Zk}. */
  record Zk(ZkError error) implements CryptoCause {
    @Override
    public Kind kind() {
      return Kind.ZK;
    }
  }

  /** {@code Groth16}. */
  record Groth16(Groth16Error error) implements CryptoCause {
    @Override
    public Kind kind() {
      return Kind.GROTH16;
    }
  }

  /** {@code Vrf}. */
  record Vrf(VrfError error) implements CryptoCause {
    @Override
    public Kind kind() {
      return Kind.VRF;
    }
  }

  /** {@code Hash}. */
  record Hash(HashError error) implements CryptoCause {
    @Override
    public Kind kind() {
      return Kind.HASH;
    }
  }

  /** {@code Merkle}. */
  record Merkle(MerkleError error) implements CryptoCause {
    @Override
    public Kind kind() {
      return Kind.MERKLE;
    }
  }

  /** {@code Trie}. */
  record Trie(TrieError error) implements CryptoCause {
    @Override
    public Kind kind() {
      return Kind.TRIE;
    }
  }

  /** {@code Poseidon}. */
  record Poseidon(PoseidonError error) implements CryptoCause {
    @Override
    public Kind kind() {
      return Kind.POSEIDON;
    }
  }

  /** {@code PoseidonMerkle}. */
  record PoseidonMerkle(PoseidonMerkleError error) implements CryptoCause {
    @Override
    public Kind kind() {
      return Kind.POSEIDON_MERKLE;
    }
  }

  /** The kinds of {@code CryptoCause}, in the order the schema lists them. */
  enum Kind {
    /** {@code Signing}. */
    SIGNING("Signing"),
    /** {@code Sigma}. */
    SIGMA("Sigma"),
    /** {@code Zk}. */
    ZK("Zk"),
    /** {@code Groth16}. */
    GROTH16("Groth16"),
    /** {@code Vrf}. */
    VRF("Vrf"),
    /** {@code Hash}. */
    HASH("Hash"),
    /** {@code Merkle}. */
    MERKLE("Merkle"),
    /** {@code Trie}. */
    TRIE("Trie"),
    /** {@code Poseidon}. */
    POSEIDON("Poseidon"),
    /** {@code PoseidonMerkle}. */
    POSEIDON_MERKLE("PoseidonMerkle");

    private final String wire;

    Kind(String wire) {
      this.wire = wire;
    }

    /**
     * The kind's name as the schema and the vectors write it: for presentation and the wire, never to branch on.
     *
     * @return the wire name
     */
    public String wire() {
      return wire;
    }
  }
}
