/**
 * dilf4s signatures, key derivation, VRFs, key-evolving signatures and sigma protocols. The normative specifications are
 * `docs/specs/signing.md`, `vrf.md`, `kes.md` and `sigma.md`; the conformance vectors in `shared/vectors` are part of
 * them.
 *
 * Malformed input (a wrong length, a key that does not decode) is a typed error; a well-formed input that fails
 * verification is `false`. An argument of the wrong type (from JavaScript, or a cast) is core's `TypeMismatch`, never a
 * verdict. No function throws.
 *
 * Not side-channel hardened: JavaScript gives no constant-time guarantee, and part of the secret-key arithmetic
 * (BIP32 and Icarus child keys, VRF and ristretto255 responses) is plain `bigint`. Verification is unaffected; sign
 * where an attacker can time you (a server, a shared host) with the Rust SDK, whose secret scalars are constant time.
 */
export type {
  BackendFailure,
  CryptoEncodingReason,
  CryptoError,
  InvalidEncoding,
  CryptoKeyReason,
  CryptoSubject,
  EcdsaSignerFailure,
  ZeroNonce,
  DerivationReason,
  EcrecoverError,
  InvalidPath,
  KesError,
  KeyError,
  MnemonicReason,
  PassphraseReason,
  PathRefusal,
  SigmaError,
  SigmaProverError,
  SignerFailure,
  SigningScheme,
  VrfError,
  WordListReason,
} from "./errors.js";
export { Secret, Signature, SigningKey, VerifyingKey, type KeyPair, type SchemeName } from "./keys.js";
export type { CryptoRefusal, Encoding, Encodings, SchemeCodec, SeedDerivation, Verifier } from "./scheme.js";
export type { Bip39Refusal } from "./bip39.js";
export type { KeyRefusal } from "./derivation.js";
export type { VrfRefusal } from "./vrf.js";
export type { KesRefusal } from "./kes.js";

export { ed25519, ed25519Bip32, type Ed25519Bip32Scheme, type Ed25519Scheme } from "./ed25519.js";
export { p256Ecdsa, secp256k1Ecdsa, type EcdsaScheme, type EcdsaSchemeName } from "./ecdsa.js";
export { bip340, Message32, taggedSchnorr, type Bip340Scheme, type SchnorrSignRefusal, type TaggedSchnorrScheme } from "./schnorr.js";
export { ristretto255Schnorr, type Ristretto255Scheme } from "./ristretto255.js";
export { blsPop, POP_DST, SIGNATURE_DST, type BlsScheme } from "./bls.js";
export { ECRECOVER_ADDRESS_BYTES, ECRECOVER_DIGEST_BYTES, ecrecover, ECRECOVER_SIGNATURE_BYTES, type NoRecoveredKey } from "./ecrecover.js";

export { generateMnemonic, Mnemonic, mnemonicToSeed, toEntropy, toMnemonic, WordList } from "./bip39.js";
export {
  bip32Secp256k1,
  ChildIndex,
  ExtendedKey,
  icarus,
  MAX_DEPTH,
  MAX_SEGMENT_DIGITS,
  parsePath,
  slip10Ed25519,
  type PublicChild,
} from "./derivation.js";

export { ecvrfDraft03, ecvrfEll2, ecvrfTai, VrfOutput, VrfProof, type Vrf, type VrfSuiteName } from "./vrf.js";
export { CardanoSumKes, CardanoSumKesKey, KesProduct, KesProductKey, KesSum, KesSumKey } from "./kes.js";

/**
 * Sigma protocols over secp256k1, byte-compatible with Ergo (`sigma.md`): propositions, the verifier and the prover
 * (`sigma.Proposition`, `sigma.verify`, `sigma.prove`, `sigma.proveWithSeed`, ...).
 */
export * as sigma from "./sigma.js";
export type { SigmaProverRefusal, SigmaRefusal } from "./sigma.js";
