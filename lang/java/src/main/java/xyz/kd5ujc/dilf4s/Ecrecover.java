package xyz.kd5ujc.dilf4s;

import static xyz.kd5ujc.dilf4s.error.Argument.*;

import java.util.Optional;

import xyz.kd5ujc.dilf4s.error.CryptoError;
import xyz.kd5ujc.dilf4s.internal.Signatures;

/** Ethereum's {@code ecrecover}: the address of the secp256k1 key that signed a 32-byte digest. */
public final class Ecrecover {
  private Ecrecover() {}

  /**
   * The signer's 20-byte address; empty when the signature recovers no key (r or s out of range, high s, or r not an
   * x-coordinate). A wrong length or a {@code v} other than 27, 28, 0 or 1 is {@code InvalidEncoding}.
   *
   * @param digest 32 bytes
   * @param signature 65 bytes, {@code r || s || v}
   * @return the address, empty, or the refusal
   */
  public static Result<Optional<byte[]>, CryptoError> recover(byte[] digest, byte[] signature) {
    return Args.of(DIGEST, digest).and(SIGNATURE, signature)
      .then(CryptoError.TypeMismatch::new, () -> Signatures.ecrecover(digest, signature));
  }

  /**
   * The Ethereum address of a secp256k1 public key: the last 20 bytes of the Keccak-256 of its uncompressed {@code x ||
   * y}.
   *
   * <p>A key is exactly SEC1's compressed form ({@code 02} or {@code 03}, then x: 33 bytes) or its uncompressed form
   * ({@code 04}, then x and y: 65 bytes). Every other encoding is refused: SEC1's identity ({@code 00}), X9.62's
   * hybrid forms ({@code 06}, {@code 07}) and the compact form of RustCrypto's {@code sec1} crate ({@code 05}, then x)
   * among them.
   *
   * @param publicKey a SEC1 key, 33 bytes compressed or 65 uncompressed
   * @return the address, or {@code InvalidKey} for bytes that are not such an encoding of a curve point
   */
  public static Result<byte[], CryptoError> address(byte[] publicKey) {
    return Args.of(PUBLIC_KEY, publicKey)
      .then(CryptoError.TypeMismatch::new, () -> Signatures.ethereumAddress(publicKey));
  }
}
