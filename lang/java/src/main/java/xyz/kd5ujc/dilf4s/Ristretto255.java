package xyz.kd5ujc.dilf4s;

import xyz.kd5ujc.dilf4s.error.CryptoError;
import xyz.kd5ujc.dilf4s.internal.Signatures;

/**
 * Schnorr signatures over ristretto255: 32-byte keys, 64-byte signatures, nonces from the caller's randomness.
 *
 * <p><strong>Nonce reuse reveals the signing key.</strong> The nonce is derived from the randomness and the signing key
 * alone ({@code docs/specs/signing.md} section 1.5: {@code k = H3(randomness || sk)}); the message is not part of it.
 * Two signatures by one key over <em>different</em> messages with the <em>same</em> randomness therefore share a nonce,
 * and anyone holding both computes the signing key from them. This binding has no signing form that draws its own
 * randomness, so the caller alone is responsible: see {@link #sign}.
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
    return verifyingKey == null || message == null || signature == null
      ? Result.err(Wrap.nullArgument("a key, a message and a signature"))
      : Signatures.ristrettoVerify(verifyingKey, message, signature);
  }

  /**
   * The signature of {@code message} with {@code randomness} for its nonce.
   *
   * <p><strong>{@code randomness} must be fresh for every signature, uniformly random and secret.</strong> Draw
   * {@link #RANDOMNESS_LENGTH} new bytes from {@link java.security.SecureRandom} for each call. Never reuse a value,
   * never derive it from a counter, a timestamp or the message, and never keep one to sign again: the nonce does not
   * depend on the message, so the same randomness under the same key for two different messages reveals the signing
   * key to anyone who sees both signatures. Randomness an observer can predict or learn reveals the key from a single
   * signature. Signing the same message twice with the same randomness gives the same signature and reveals nothing
   * more.
   *
   * @param signingKey 32 bytes
   * @param message the message
   * @param randomness {@link #RANDOMNESS_LENGTH} bytes
   * @return the signature, or the refusal
   */
  public static Result<byte[], CryptoError> sign(byte[] signingKey, byte[] message, byte[] randomness) {
    return signingKey == null || message == null || randomness == null
      ? Result.err(Wrap.nullArgument("a key, a message and randomness"))
      : Signatures.ristrettoSign(signingKey, message, randomness);
  }

  /**
   * The verifying key of {@code signingKey}.
   *
   * @param signingKey 32 bytes
   * @return the verifying key, or the refusal
   */
  public static Result<byte[], CryptoError> publicKey(byte[] signingKey) {
    return signingKey == null ? Result.err(Wrap.nullArgument("a key")) : Signatures.ristrettoPublicKey(signingKey);
  }

  /**
   * The key pair of a 32-byte seed.
   *
   * @param seed 32 bytes
   * @return the pair, or the refusal
   */
  public static Result<Signing.KeyPair, CryptoError> fromSeed(byte[] seed) {
    return seed == null ? Result.err(Wrap.nullArgument("a seed")) : Signatures.ristrettoFromSeed(seed);
  }

  /**
   * {@code verifyingKey}, if the scheme accepts it.
   *
   * @param verifyingKey the key
   * @return a copy of the key, or the refusal
   */
  public static Result<byte[], CryptoError> checkVerifyingKey(byte[] verifyingKey) {
    return verifyingKey == null ? Result.err(Wrap.nullArgument("a key")) : Signatures.ristrettoCheckKey(verifyingKey);
  }
}
