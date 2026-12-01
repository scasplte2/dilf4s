package xyz.kd5ujc.dilf4s;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;

import java.util.Arrays;

import org.junit.jupiter.api.Test;

final class SecretRenderingTest {

  @Test
  void anExtendedKeyRendersNeitherItsKeyNorItsChainCode() {
    final byte[] key = new byte[32];
    final byte[] chainCode = new byte[32];
    Arrays.fill(key, (byte) 0x5a);
    Arrays.fill(chainCode, (byte) 0xc3);
    final String rendered = new Signing.ExtendedKey(key, chainCode).toString();
    assertEquals("ExtendedKey(<redacted>)", rendered);
    // every hex digit pair of either secret would be "5a" or "c3"
    assertFalse(rendered.contains("5a"), "a byte of the key");
    assertFalse(rendered.contains("c3"), "a byte of the chain code");
  }
}
