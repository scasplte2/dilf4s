package xyz.kd5ujc.dilf4s;

import static xyz.kd5ujc.dilf4s.error.Argument.*;

import xyz.kd5ujc.dilf4s.error.CryptoError;
import xyz.kd5ujc.dilf4s.internal.Signatures;

/**
 * Schnorr signatures over ristretto255: 32-byte keys, 64-byte signatures, nonces from the caller's randomness.
 *
 * <p>The nonce is hedged: it is derived from the randomness, the signing key and the message ({@code
 * docs/specs/signing.md} section 1.5: {@code k = Hn(randomness || sk || message)}). Repeating the randomness for a
 * different message therefore no longer forces a repeated nonce, and does not reveal the key the way a shared nonce
 * does, but the randomness should still be fresh for every signature. This binding has no signing form that draws its
 * own randomness: see {@link #sign}.
 */
public final class Ristretto255 {
  private Ristretto255() {}

  /** The nonce randomness {@link #sign} takes, in bytes. */
  public static final int RANDOMNESS_LENGTH = Signatures.RistrettoRandomnessLength();

  /**
   * Verification.
   *
   * @param verifyingKey 32 bytes
   * @param message the message
   * @param signature 64 bytes
   * @return whether it verifies, or the refusal of a malformed key or signature
   */
  public static Result<Boolean, CryptoError> verify(byte[] verifyingKey, byte[] message, byte[] signature) {
    return Args.of(VERIFYING_KEY, verifyingKey).and(MESSAGE, message).and(SIGNATURE, signature)
      .then(CryptoError.TypeMismatch::new, () -> Signatures.ristrettoVerify(verifyingKey, message, signature));
  }

  /**
   * The signature of {@code message} with {@code randomness} for its nonce.
   *
   * <p><strong>{@code randomness} should be fresh for every signature.</strong> Draw {@link #RANDOMNESS_LENGTH} new
   * bytes from {@link java.security.SecureRandom} for each call. The nonce also depends on the message, so the same
   * randomness under the same key for two different messages no longer forces a repeated nonce and does not reveal the
   * key. Fresh randomness can still mitigate some fault and side-channel attacks. Signing the same message twice with
   * the same randomness gives the same signature.
   *
   * @param signingKey 32 bytes
   * @param message the message
   * @param randomness {@link #RANDOMNESS_LENGTH} bytes
   * @return the signature, or the refusal
   */
  public static Result<byte[], CryptoError> sign(byte[] signingKey, byte[] message, byte[] randomness) {
    return Args.of(SIGNING_KEY, signingKey).and(MESSAGE, message).and(RANDOMNESS, randomness)
      .then(CryptoError.TypeMismatch::new, () -> Signatures.ristrettoSign(signingKey, message, randomness));
  }

  /**
   * The verifying key of {@code signingKey}.
   *
   * @param signingKey 32 bytes
   * @return the verifying key, or the refusal
   */
  public static Result<byte[], CryptoError> publicKey(byte[] signingKey) {
    return Args.of(SIGNING_KEY, signingKey)
      .then(CryptoError.TypeMismatch::new, () -> Signatures.ristrettoPublicKey(signingKey));
  }

  /**
   * The key pair of a 32-byte seed.
   *
   * @param seed 32 bytes
   * @return the pair, or the refusal
   */
  public static Result<Signing.KeyPair, CryptoError> fromSeed(byte[] seed) {
    return Args.of(SEED, seed)
      .then(CryptoError.TypeMismatch::new, () -> Signatures.ristrettoFromSeed(seed));
  }

  /**
   * {@code verifyingKey}, if the scheme accepts it.
   *
   * @param verifyingKey the key
   * @return a copy of the key, or the refusal
   */
  public static Result<byte[], CryptoError> checkVerifyingKey(byte[] verifyingKey) {
    return Args.of(VERIFYING_KEY, verifyingKey)
      .then(CryptoError.TypeMismatch::new, () -> Signatures.ristrettoCheckKey(verifyingKey));
  }
}
