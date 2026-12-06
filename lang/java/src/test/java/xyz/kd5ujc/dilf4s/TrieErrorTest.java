package xyz.kd5ujc.dilf4s;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static xyz.kd5ujc.dilf4s.V.*;

import java.io.IOException;
import java.util.AbstractList;
import java.util.AbstractMap;
import java.util.List;
import java.util.Map;
import java.util.Optional;
import java.util.concurrent.atomic.AtomicInteger;

import org.junit.jupiter.api.Test;

import xyz.kd5ujc.dilf4s.error.HashError;
import xyz.kd5ujc.dilf4s.error.TrieError;

final class TrieErrorTest {
  private static final Hashing.Algorithm SHA256 = Hashing.Algorithm.SHA_256;

  /** A trusted root of {@code actual} bytes, refused by its typed digest subject and the hash's refusal. */
  private static TrieError rootWidth(long actual) {
    return new TrieError.Encoding(new TrieError.EncodingReason.InvalidDigest(new TrieError.DigestSubject.Root(), new HashError.InvalidLength(SHA256, 32, actual)));
  }

  private static Value.Map named(List<Value.Map> rows, String name) {
    final List<Value.Map> found = rows.stream().filter(r -> str(r, "name").equals(name)).toList();
    assertEquals(1, found.size(), name);
    return found.getFirst();
  }

  @Test
  void checkRefusesATrustedRootOfAnotherWidthFirst() throws IOException {
    final Value.Map fixture = named(rows(file("trie_v2.json"), "fixtures"), "fixed-2");
    final Trie.KeyMode mode = ok(Trie.fixed(2), "fixed");
    final String root = str(fixture, "root");
    final Value proof = cbor(str(map(get(fixture, "proof")), "cbor"));
    assertEquals(rootWidth(0), err(Trie.check(SHA256, mode, new byte[0], proof), "an empty root"));
    assertEquals(rootWidth(31), err(Trie.check(SHA256, mode, new byte[31], proof), "a short root"));
    assertEquals(rootWidth(33), err(Trie.check(SHA256, mode, new byte[33], proof), "a long root"));
    assertEquals(new TrieError.RootMismatch("00".repeat(32), root), err(Trie.check(SHA256, mode, new byte[32], proof), "another root"));
  }

  /** A claimed entry that counts the reads of its key: the boundary's type check is one, the claim's own check another. */
  private static final class CountedEntry extends AbstractMap.SimpleImmutableEntry<byte[], Value> {
    private static final long serialVersionUID = 1L;

    private final transient AtomicInteger reads;

    CountedEntry(byte[] key, Value value, AtomicInteger reads) {
      super(key, value);
      this.reads = reads;
    }

    @Override
    public byte[] getKey() {
      reads.incrementAndGet();
      return super.getKey();
    }
  }

  private static List<Integer> counts(List<AtomicInteger> reads) {
    return reads.stream().map(AtomicInteger::get).toList();
  }

  /** The caller's claims as a list that counts each element's fetches, by index. */
  private static final class CountedList extends AbstractList<Map.Entry<byte[], Value>> {
    private final List<Map.Entry<byte[], Value>> entries;
    private final List<AtomicInteger> fetches;

    CountedList(List<Map.Entry<byte[], Value>> entries, List<AtomicInteger> fetches) {
      this.entries = entries;
      this.fetches = fetches;
    }

    @Override
    public Map.Entry<byte[], Value> get(int index) {
      fetches.get(index).incrementAndGet();
      return entries.get(index);
    }

    @Override
    public int size() {
      return entries.size();
    }
  }

  @Test
  void listingsRefuseARootOfAnotherWidthBeforeTheyReadAClaim() {
    final Trie.KeyMode mode = ok(Trie.variable(4), "variable");
    final Value proof = Value.nul();
    final List<AtomicInteger> reads = List.of(new AtomicInteger(), new AtomicInteger(), new AtomicInteger());
    final List<AtomicInteger> fetches = List.of(new AtomicInteger(), new AtomicInteger(), new AtomicInteger());
    final List<Map.Entry<byte[], Value>> entries = new CountedList(List.of(
      new CountedEntry(new byte[] {1}, Value.integer(1), reads.get(0)),
      new CountedEntry(new byte[] {2}, Value.nul(), reads.get(1)),
      new CountedEntry(new byte[] {3}, Value.integer(3), reads.get(2))), fetches);
    assertEquals(rootWidth(31), err(Trie.verifyPrefix(SHA256, mode, new byte[31], new byte[0], entries, proof), "a prefix listing, a short root"));
    assertEquals(rootWidth(33), err(Trie.verifyRange(SHA256, mode, new byte[33], new byte[0], Optional.of(new byte[] {9}), entries, proof), "a range listing, a long root"));
    assertEquals(List.of(0, 0, 0), counts(fetches), "a root of another width is refused before any entry is fetched");
    assertEquals(List.of(0, 0, 0), counts(reads), "or any key read");
    assertEquals(new TrieError.Encoding(new TrieError.EncodingReason.NullEntryValue()),
      err(Trie.verifyRange(SHA256, mode, new byte[32], new byte[0], Optional.empty(), entries, proof), "a range listing, a null second value"));
    assertEquals(List.of(2, 2, 1), counts(fetches),
      "each entry fetched once for its null check; then each through the refused one once more, in order, and none after it");
    assertEquals(List.of(2, 2, 1), counts(reads), "each key read once for its type, and once more as its entry is checked before its key is copied");
  }

  @Test
  void checkRefusesARootOfAnotherWidthBeforeTheProof() throws IOException {
    final List<Value.Map> malformed = rows(file("trie_v2.json"), "malformed");
    final Value.Map undecodable = named(malformed, "trailing-record");
    final Value.Map unstructured = named(malformed, "fixed-leaf-too-short");
    final byte[] wide = new byte[33];
    final Trie.KeyMode variable1 = ok(Trie.variable(1), "variable");
    final Trie.KeyMode fixed2 = ok(Trie.fixed(2), "fixed");
    assertEquals(rootWidth(33),
      err(Trie.check(SHA256, variable1, wide, cbor(str(undecodable, "cbor"))), "an undecodable proof, a wide root"));
    assertEquals(new TrieError.Encoding(new TrieError.EncodingReason.TrailingRecords()),
      err(Trie.check(SHA256, variable1, hexAt(undecodable, "root"), cbor(str(undecodable, "cbor"))), "an undecodable proof, its own root"));
    assertEquals(rootWidth(33),
      err(Trie.check(SHA256, fixed2, wide, cbor(str(unstructured, "cbor"))), "an unstructured proof, a wide root"));
    assertEquals(new TrieError.InvalidProof(new TrieError.ProofReason.LeafEnd(8, new TrieError.KeyMode.Fixed(2))),
      err(Trie.check(SHA256, fixed2, hexAt(unstructured, "root"), cbor(str(unstructured, "cbor"))), "an unstructured proof, its own root"));
  }
}
