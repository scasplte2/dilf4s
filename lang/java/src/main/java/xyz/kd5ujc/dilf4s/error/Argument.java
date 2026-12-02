package xyz.kd5ujc.dilf4s.error;

/**
 * The argument a {@code TypeMismatch} names: which argument of the call was null, by the name of the parameter that
 * took it. A call checks its arguments in order, each in O(1), then the parts of each argument (a collection's
 * elements, a record's components), and names the first found absent. A call whose reference checks sizes or
 * fixed-width inputs alone (a count, a range, a width, a depth) runs those checks between the two, refused as their
 * own kinds (the Java README lists the calls).
 */
public enum Argument {
  /** {@code algorithm}: a hash algorithm. */
  ALGORITHM("algorithm"),
  /** {@code alpha}: a VRF input. */
  ALPHA("alpha"),
  /** {@code aux}: BIP-340 auxiliary randomness. */
  AUX("aux"),
  /** {@code backends}: the loaded native backends. */
  BACKENDS("backends"),
  /** {@code bytes}: bytes to decode or read. */
  BYTES("bytes"),
  /** {@code chainCode}: a BIP-32 chain code. */
  CHAIN_CODE("chainCode"),
  /** {@code claim}: a trie claim: a value, or its absence. */
  CLAIM("claim"),
  /** {@code claimed}: versions and the roots claimed for them. */
  CLAIMED("claimed"),
  /** {@code compiled}: a compiled JLVM program. */
  COMPILED("compiled"),
  /** {@code construction}: a KES construction. */
  CONSTRUCTION("construction"),
  /** {@code data}: data: bytes to hash, or a JLVM program's input. */
  DATA("data"),
  /** {@code denominator}: a rational's denominator. */
  DENOMINATOR("denominator"),
  /** {@code digest}: a message digest. */
  DIGEST("digest"),
  /** {@code dst}: a domain separation tag. */
  DST("dst"),
  /** {@code entries}: entries: of a map, a trie or a Poseidon tree. */
  ENTRIES("entries"),
  /** {@code entropy}: BIP-39 entropy. */
  ENTROPY("entropy"),
  /** {@code env}: a JLVM program's bindings. */
  ENV("env"),
  /** {@code from}: a range's lower bound. */
  FROM("from"),
  /** {@code hex}: hex text. */
  HEX("hex"),
  /** {@code index}: a child index. */
  INDEX("index"),
  /** {@code inputs}: Poseidon inputs. */
  INPUTS("inputs"),
  /** {@code items}: an array's items. */
  ITEMS("items"),
  /** {@code key}: a key: of a map, a trie or a state, or a signing key. */
  KEY("key"),
  /** {@code language}: a BIP-39 language. */
  LANGUAGE("language"),
  /** {@code leaf}: a leaf. */
  LEAF("leaf"),
  /** {@code leafHash}: a leaf hash. */
  LEAF_HASH("leafHash"),
  /** {@code leafHashes}: leaf hashes. */
  LEAF_HASHES("leafHashes"),
  /** {@code left}: a left operand. */
  LEFT("left"),
  /** {@code message}: a message. */
  MESSAGE("message"),
  /** {@code mnemonic}: a BIP-39 mnemonic. */
  MNEMONIC("mnemonic"),
  /** {@code mode}: a trie's key mode. */
  MODE("mode"),
  /** {@code name}: a name. */
  NAME("name"),
  /** {@code namespace}: a state namespace. */
  NAMESPACE("namespace"),
  /** {@code newRoot}: a newer root. */
  NEW_ROOT("newRoot"),
  /** {@code numerator}: a rational's numerator. */
  NUMERATOR("numerator"),
  /** {@code oldRoot}: an older root. */
  OLD_ROOT("oldRoot"),
  /** {@code pairs}: pairs of points. */
  PAIRS("pairs"),
  /** {@code parent}: a parent key. */
  PARENT("parent"),
  /** {@code passphrase}: a passphrase. */
  PASSPHRASE("passphrase"),
  /** {@code path}: a derivation path, or a proof's path. */
  PATH("path"),
  /** {@code phrase}: a mnemonic phrase. */
  PHRASE("phrase"),
  /** {@code pi}: a VRF proof. */
  PI("pi"),
  /** {@code point}: a curve point. */
  POINT("point"),
  /** {@code position}: a tree position. */
  POSITION("position"),
  /** {@code prefix}: a key prefix. */
  PREFIX("prefix"),
  /** {@code profile}: a Merkle tree profile. */
  PROFILE("profile"),
  /** {@code program}: a JLVM program. */
  PROGRAM("program"),
  /** {@code programVKey}: an SP1 program's verifying key. */
  PROGRAM_VKEY("programVKey"),
  /** {@code proof}: a proof. */
  PROOF("proof"),
  /** {@code proposition}: a sigma proposition. */
  PROPOSITION("proposition"),
  /** {@code publicKey}: a public key. */
  PUBLIC_KEY("publicKey"),
  /** {@code publicValues}: an SP1 program's public values. */
  PUBLIC_VALUES("publicValues"),
  /** {@code randomness}: nonce randomness. */
  RANDOMNESS("randomness"),
  /** {@code right}: a right operand. */
  RIGHT("right"),
  /** {@code root}: a root: of a tree, or of a key derivation. */
  ROOT("root"),
  /** {@code scalar}: a scalar. */
  SCALAR("scalar"),
  /** {@code secret}: a secret. */
  SECRET("secret"),
  /** {@code seed}: a seed. */
  SEED("seed"),
  /** {@code signature}: a signature. */
  SIGNATURE("signature"),
  /** {@code signatures}: signatures. */
  SIGNATURES("signatures"),
  /** {@code signingKey}: a signing key. */
  SIGNING_KEY("signingKey"),
  /** {@code suite}: a VRF suite. */
  SUITE("suite"),
  /** {@code tag}: a domain tag. */
  TAG("tag"),
  /** {@code text}: text to parse, or text for a value. */
  TEXT("text"),
  /** {@code until}: a range's upper bound, if it has one. */
  UNTIL("until"),
  /** {@code value}: a value. */
  VALUE("value"),
  /** {@code verifyingKey}: a verifying key. */
  VERIFYING_KEY("verifyingKey"),
  /** {@code verifyingKeys}: verifying keys. */
  VERIFYING_KEYS("verifyingKeys"),
  /** {@code words}: a word list. */
  WORDS("words");

  private final String parameter;

  Argument(String parameter) {
    this.parameter = parameter;
  }

  /**
   * The name of the parameter that took it, for presentation.
   *
   * @return the parameter's name
   */
  public String parameter() {
    return parameter;
  }
}
