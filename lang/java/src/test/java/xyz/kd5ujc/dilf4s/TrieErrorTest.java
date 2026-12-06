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
    assertEquals(List.of(2, 2, 1), counts(reads),
      "each key read once for its type, and once more as its entry is checked and then copied from that one read");
  }

  private static final long MAX_PROOF_WEIGHT = 16777216L;

  /** A bytes value over the proof weight cap: bytes weigh one more than their length. */
  private static Value overCap() {
    return bytesValue(new byte[(int) MAX_PROOF_WEIGHT]);
  }

  @Test
  void theProofsWeightIsCheckedAfterTheClaimsBeforeTheProofDecodes() {
    final Trie.KeyMode mode = ok(Trie.fixed(1), "fixed");
    final byte[] root = new byte[32];
    final Value heavy = overCap();
    final Value one = Value.integer(1);
    final TrieError over = new TrieError.Encoding(new TrieError.EncodingReason.ProofWeight(MAX_PROOF_WEIGHT));
    final TrieError tooLarge = new TrieError.TooLarge(MAX_PROOF_WEIGHT);
    assertEquals(new TrieError.InvalidKey(new TrieError.KeyReason.FixedLength(1, 2)),
      err(Trie.verify(SHA256, mode, root, new byte[] {1, 2}, Optional.of(one), heavy), "a lookup: the key first"));
    assertEquals(tooLarge, err(Trie.verify(SHA256, mode, root, new byte[] {1}, Optional.of(heavy), heavy), "a lookup: then the claim's weight"));
    assertEquals(over, err(Trie.verify(SHA256, mode, root, new byte[] {1}, Optional.of(one), heavy), "a lookup: then the proof's weight"));
    final List<Map.Entry<byte[], Value>> nullFirst = List.of(Map.entry(new byte[] {1}, Value.nul()), Map.entry(new byte[] {1, 2}, one));
    final List<Map.Entry<byte[], Value>> claimsOver = List.of(Map.entry(new byte[] {1}, heavy));
    final TrieError nullEntry = new TrieError.Encoding(new TrieError.EncodingReason.NullEntryValue());
    assertEquals(nullEntry, err(Trie.verifyPrefix(SHA256, mode, root, new byte[0], nullFirst, heavy), "a prefix: a null claim first"));
    assertEquals(nullEntry, err(Trie.verifyRange(SHA256, mode, root, new byte[0], Optional.empty(), nullFirst, heavy), "a range: a null claim first"));
    assertEquals(tooLarge, err(Trie.verifyPrefix(SHA256, mode, root, new byte[0], claimsOver, heavy), "a prefix: the claims' weight first"));
    assertEquals(tooLarge, err(Trie.verifyRange(SHA256, mode, root, new byte[0], Optional.empty(), claimsOver, heavy), "a range: the claims' weight first"));
    final List<AtomicInteger> reads = List.of(new AtomicInteger(), new AtomicInteger());
    final List<AtomicInteger> fetches = List.of(new AtomicInteger(), new AtomicInteger());
    final List<Map.Entry<byte[], Value>> checked = new CountedList(List.of(
      new CountedEntry(new byte[] {1}, one, reads.get(0)),
      new CountedEntry(new byte[] {2}, one, reads.get(1))), fetches);
    assertEquals(over, err(Trie.verifyPrefix(SHA256, mode, root, new byte[0], checked, heavy), "a prefix: then the proof's weight"));
    assertEquals(over, err(Trie.verifyRange(SHA256, mode, root, new byte[0], Optional.empty(), checked, heavy), "a range: then the proof's weight"));
    assertEquals(List.of(4, 4), counts(fetches), "each call fetches each entry once for its type and once for its claim");
    assertEquals(List.of(4, 4), counts(reads), "and reads each key once for each: its check and its copy share the second read");
  }

  /** A claimed entry that writes its key into one array the caller reuses for every entry, and returns that array. */
  private static final class Reused implements Map.Entry<byte[], Value> {
    private final byte[] shared;
    private final byte[] key;
    private final Value value;

    Reused(byte[] shared, byte[] key, Value value) {
      this.shared = shared;
      this.key = key;
      this.value = value;
    }

    @Override
    public byte[] getKey() {
      System.arraycopy(key, 0, shared, 0, key.length);
      return shared;
    }

    @Override
    public Value getValue() {
      return value;
    }

    @Override
    public Value setValue(Value v) {
      throw new UnsupportedOperationException("a claim is read, never written");
    }
  }

  @Test
  void aRangeHoldsEachKeyAsItsEntryReturnedIt() throws IOException {
    final Value.Map c = named(rows(file("refusals_v2.json"), "cases"), "trie range verify: [0x01, unbounded) lists both keys");
    final Trie.KeyMode mode = ok(Trie.fixed(1), "fixed");
    final Value proof = built(get(c, "input"));
    final List<Map.Entry<byte[], Value>> copied = rows(c, "entries").stream().map(e -> Map.entry(hexAt(e, "key"), built(get(e, "value")))).toList();
    assertEquals(true, ok(Trie.verifyRange(SHA256, mode, hexAt(c, "root"), hexAt(c, "from"), Optional.empty(), copied, proof), "keys of their own"));
    final byte[] shared = new byte[1];
    final List<Map.Entry<byte[], Value>> reused = rows(c, "entries").stream()
      .<Map.Entry<byte[], Value>>map(e -> new Reused(shared, hexAt(e, "key"), built(get(e, "value"))))
      .toList();
    assertEquals(true, ok(Trie.verifyRange(SHA256, mode, hexAt(c, "root"), hexAt(c, "from"), Optional.empty(), reused, proof), "one array for every key"));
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
