package xyz.kd5ujc.dilf4s;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static xyz.kd5ujc.dilf4s.V.*;

import java.io.IOException;
import java.util.List;

import org.junit.jupiter.api.Test;

import xyz.kd5ujc.dilf4s.error.TrieError;

final class TrieErrorTest {
  private static final Hashing.Algorithm SHA256 = Hashing.Algorithm.SHA_256;

  private static Value.Map named(List<Value.Map> rows, String name) {
    final List<Value.Map> found = rows.stream().filter(r -> str(r, "name").equals(name)).toList();
    assertEquals(1, found.size(), name);
    return found.getFirst();
  }

  @Test
  void checkNamesATrustedRootOfAnotherWidthByItsLength() throws IOException {
    final Value.Map fixture = named(rows(file("trie_v1.json"), "fixtures"), "fixed-2");
    final Trie.KeyMode mode = ok(Trie.fixed(2), "fixed");
    final String root = str(fixture, "root");
    final Value proof = cbor(str(map(get(fixture, "proof")), "cbor"));
    assertEquals(new TrieError.RootMismatch("a root of 0 bytes", root), err(Trie.check(SHA256, mode, new byte[0], proof), "an empty root"));
    assertEquals(new TrieError.RootMismatch("a root of 31 bytes", root), err(Trie.check(SHA256, mode, new byte[31], proof), "a short root"));
    assertEquals(new TrieError.RootMismatch("a root of 33 bytes", root), err(Trie.check(SHA256, mode, new byte[33], proof), "a long root"));
    assertEquals(new TrieError.RootMismatch("00".repeat(32), root), err(Trie.check(SHA256, mode, new byte[32], proof), "another root"));
  }

  @Test
  void checkRefusesTheProofBeforeARootOfAnotherWidth() throws IOException {
    final List<Value.Map> malformed = rows(file("trie_v1.json"), "malformed");
    final Value.Map undecodable = named(malformed, "trailing-record");
    final Value.Map unstructured = named(malformed, "fixed-leaf-too-short");
    assertEquals("Encoding", str(undecodable, "error"));
    assertEquals("InvalidProof", str(unstructured, "error"));
    final byte[] wide = new byte[33];
    final Trie.KeyMode variable1 = ok(Trie.variable(1), "variable");
    final Trie.KeyMode fixed2 = ok(Trie.fixed(2), "fixed");
    final TrieError decoding = err(Trie.check(SHA256, variable1, wide, cbor(str(undecodable, "cbor"))), "an undecodable proof");
    final TrieError structure = err(Trie.check(SHA256, fixed2, wide, cbor(str(unstructured, "cbor"))), "an unstructured proof");
    assertEquals(err(Trie.check(SHA256, variable1, hexAt(undecodable, "root"), cbor(str(undecodable, "cbor"))), "its own root"), decoding);
    assertEquals(err(Trie.check(SHA256, fixed2, hexAt(unstructured, "root"), cbor(str(unstructured, "cbor"))), "its own root"), structure);
    assertEquals("Encoding", decoding.kind());
    assertEquals("InvalidProof", structure.kind());
  }
}
