package xyz.kd5ujc.dilf4s;

import static org.junit.jupiter.api.Assertions.assertEquals;

import org.junit.jupiter.api.Test;

import xyz.kd5ujc.dilf4s.error.CryptoError;

final class EcrecoverErrorTest {

  @Test
  void nativeFailuresRetainTheirProtocolCategory() {
    assertEquals(new CryptoError.InvalidKey("not a secp256k1 public key"),
      V.err(Ecrecover.address(new byte[0]), "invalid public key"));
    final CryptoError digest = V.err(Ecrecover.recover(new byte[31], new byte[65]), "short digest");
    assertEquals(new CryptoError.InvalidEncoding(CryptoError.Subject.Input.ECRECOVER_DIGEST,
      new CryptoError.EncodingReason.Recovery(new CryptoError.RecoveryError.DigestLength(31))), digest);
    assertEquals("the digest is 32 bytes, got 31", ((CryptoError.InvalidEncoding) digest).message());
    final CryptoError shortSignature = V.err(Ecrecover.recover(new byte[32], new byte[64]), "short signature");
    assertEquals(new CryptoError.InvalidEncoding(CryptoError.Subject.Input.ECRECOVER_SIGNATURE,
      new CryptoError.EncodingReason.Recovery(new CryptoError.RecoveryError.SignatureLength(64))), shortSignature);
    assertEquals("a signature is 65 bytes (r ‖ s ‖ v), got 64", ((CryptoError.InvalidEncoding) shortSignature).message());
    final byte[] signature = new byte[65];
    signature[64] = 2;
    final CryptoError recoveryId = V.err(Ecrecover.recover(new byte[32], signature), "invalid recovery ID");
    assertEquals(new CryptoError.InvalidEncoding(CryptoError.Subject.Input.ECRECOVER_SIGNATURE,
      new CryptoError.EncodingReason.Recovery(new CryptoError.RecoveryError.InvalidRecoveryId(2))), recoveryId);
    assertEquals("ecrecover signature", ((CryptoError.InvalidEncoding) recoveryId).what());
    assertEquals("v is 27 or 28 (or 0 or 1), got 2", ((CryptoError.InvalidEncoding) recoveryId).message());
  }
}
