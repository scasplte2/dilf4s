package xyz.kd5ujc.dilf4s;

import static org.junit.jupiter.api.Assertions.assertEquals;

import org.junit.jupiter.api.Test;

import xyz.kd5ujc.dilf4s.error.ExpansionRefusal;
import xyz.kd5ujc.dilf4s.error.HashError;

final class HashErrorTest {

  @Test
  void refusalsNameTheirAlgorithmAsATypedMember() {
    assertEquals(new HashError.InvalidLength(Hashing.Algorithm.SHA3_512, 64, 1),
      V.err(Hashing.digestFromBytes(Hashing.Algorithm.SHA3_512, new byte[1]), "short SHA3-512 bytes"));
    assertEquals(new HashError.InvalidLength(Hashing.Algorithm.SHA3_512, 64, 1),
      V.err(Hashing.digestFromHex(Hashing.Algorithm.SHA3_512, "ab"), "short SHA3-512 hex"));
    assertEquals(new HashError.InvalidExpansion(ExpansionRefusal.EMPTY_DST, Hashing.Algorithm.BLAKE2B_512, 16320),
      V.err(Hashing.expandMessageXmd(Hashing.Algorithm.BLAKE2B_512, new byte[0], new byte[0], 32), "empty DST"));
  }
}
