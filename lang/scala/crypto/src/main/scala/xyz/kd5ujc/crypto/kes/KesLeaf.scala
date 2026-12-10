package xyz.kd5ujc.crypto.kes

import xyz.kd5ujc.crypto.signing.{CryptoError, Ed25519}

import scodec.bits.ByteVector

/**
 * A refusal of a KES operation that signs with a leaf (a signature; a product's key, whose super leaf certifies each
 * sub tree): the scheme's own ([[KesError]]), or the leaf's Ed25519 signer's, a nonce of zero
 * ([[CryptoError.KeyReason.ZeroNonce]]), whose signature would give the leaf key away. As TypeScript's
 * `KesError | ZeroNonce`, the leaf's refusal is the `InvalidKey` its signer gives, unwrapped: its wire form is
 * `crypto-error`'s.
 */
type KesRefusal = KesError | CryptoError.InvalidKey

/** How a KES leaf signs. */
private[crypto] object KesLeaf {

  /** A leaf's 32-byte Ed25519 seed and the message, to the 64-byte signature or the signer's refusal. */
  type Signer = (ByteVector, ByteVector) => Either[CryptoError.InvalidKey, ByteVector]

  /** Ed25519's own signer (RFC 8032, with SHA-512), which refuses a nonce of zero: every construction's leaves. */
  val ed25519: Signer = (seed, message) => Ed25519.signSeed(Ed25519.sha512)(seed, message)
}
