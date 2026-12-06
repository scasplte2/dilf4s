package xyz.kd5ujc.dilf4s;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static xyz.kd5ujc.dilf4s.V.*;

import java.io.IOException;
import java.util.AbstractList;
import java.util.AbstractMap;
import java.util.List;
import java.util.Map;
import java.util.Optional;
import java.util.OptionalLong;
import java.util.concurrent.atomic.AtomicInteger;

import org.junit.jupiter.api.Test;

import xyz.kd5ujc.dilf4s.error.HashError;
import xyz.kd5ujc.dilf4s.error.HostType;
import xyz.kd5ujc.dilf4s.error.SchemaReason;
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

  /**
   * A claimed entry whose caller reuses one array: {@code getKey} writes the entry's key into it and returns it, and
   * {@code getValue} scribbles over it.
   */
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
      java.util.Arrays.fill(shared, (byte) 0xff);
      return value;
    }

    @Override
    public Value setValue(Value v) {
      throw new UnsupportedOperationException("a claim is read, never written");
    }
  }

  @Test
  void aListingHoldsEachKeyAsItsEntryReturnedIt() throws IOException {
    final Value.Map c = named(rows(file("refusals_v2.json"), "cases"), "trie range verify: [0x01, unbounded) lists both keys");
    final Trie.KeyMode mode = ok(Trie.fixed(1), "fixed");
    final Value proof = built(get(c, "input"));
    final byte[] root = hexAt(c, "root");
    final List<Map.Entry<byte[], Value>> copied = rows(c, "entries").stream().map(e -> Map.entry(hexAt(e, "key"), built(get(e, "value")))).toList();
    assertEquals(true, ok(Trie.verifyRange(SHA256, mode, root, hexAt(c, "from"), Optional.empty(), copied, proof), "a range, keys of their own"));
    assertEquals(true, ok(Trie.verifyPrefix(SHA256, mode, root, new byte[] {1}, copied.subList(0, 1), proof), "a prefix, keys of their own"));
    final byte[] shared = new byte[1];
    final List<Map.Entry<byte[], Value>> reused = rows(c, "entries").stream()
      .<Map.Entry<byte[], Value>>map(e -> new Reused(shared, hexAt(e, "key"), built(get(e, "value"))))
      .toList();
    assertEquals(true, ok(Trie.verifyRange(SHA256, mode, root, hexAt(c, "from"), Optional.empty(), reused, proof), "a range, one array for every key"));
    assertEquals(true, ok(Trie.verifyPrefix(SHA256, mode, root, new byte[] {1}, reused.subList(0, 1), proof), "a prefix, one array for every key"));
  }

  /** A claimed entry whose {@code getValue} first runs {@code rewrite}, the caller's code changing arrays it passed. */
  private static final class Rewriting implements Map.Entry<byte[], Value> {
    private final byte[] key;
    private final Value value;
    private final Runnable rewrite;

    Rewriting(byte[] key, Value value, Runnable rewrite) {
      this.key = key;
      this.value = value;
      this.rewrite = rewrite;
    }

    @Override
    public byte[] getKey() {
      return key;
    }

    @Override
    public Value getValue() {
      rewrite.run();
      return value;
    }

    @Override
    public Value setValue(Value v) {
      throw new UnsupportedOperationException("a claim is read, never written");
    }
  }

  @Test
  void aListingAnswersTheRootAndQueryItWasGiven() throws IOException {
    final List<Value.Map> cases = rows(file("refusals_v2.json"), "cases");
    final Value.Map c = named(cases, "trie range verify: [0x01, 0x02) lists key 0x01");
    final Trie.KeyMode mode = ok(Trie.fixed(1), "fixed");
    final Value proof = built(get(c, "input"));
    final Map.Entry<byte[], Value> first = Map.entry(hexAt(rows(c, "entries").getFirst(), "key"), built(get(rows(c, "entries").getFirst(), "value")));
    final byte[] rangeRoot = hexAt(c, "root");
    final byte[] until = hexAt(c, "until");
    final Runnable rewriteRange = () -> {
      java.util.Arrays.fill(until, (byte) 1);
      java.util.Arrays.fill(rangeRoot, (byte) 0);
    };
    assertEquals(true, ok(Trie.verifyRange(SHA256, mode, rangeRoot, hexAt(c, "from"), Optional.of(until), List.of(new Rewriting(first.getKey(), first.getValue(), rewriteRange)), proof),
      "a range whose root and until a claim's getter rewrites: [0x01, 0x02) still"));
    final byte[] prefixRoot = hexAt(c, "root");
    final byte[] prefix = new byte[] {1};
    final Runnable rewritePrefix = () -> {
      java.util.Arrays.fill(prefix, (byte) 2);
      java.util.Arrays.fill(prefixRoot, (byte) 0);
    };
    assertEquals(true, ok(Trie.verifyPrefix(SHA256, mode, prefixRoot, prefix, List.of(new Rewriting(first.getKey(), first.getValue(), rewritePrefix)), proof),
      "a prefix whose root and bytes a claim's getter rewrites: 0x01 still"));
    // a query is taken to the mode's longest key plus one byte: a longer one answers as it would whole
    final byte[] root = hexAt(c, "root");
    final Value.Map both = named(cases, "trie range verify: [0x01, unbounded) lists both keys");
    final List<Map.Entry<byte[], Value>> bothEntries = rows(both, "entries").stream().map(e -> Map.entry(hexAt(e, "key"), built(get(e, "value")))).toList();
    final byte[] longUntil = new byte[65];
    longUntil[0] = 2;
    final byte[] longPrefix = new byte[65];
    longPrefix[0] = 1;
    assertEquals(true, ok(Trie.verifyRange(SHA256, mode, root, new byte[] {1}, Optional.of(longUntil), bothEntries, proof), "[0x01, 0x02 00..): both keys"));
    assertEquals(false, ok(Trie.verifyRange(SHA256, mode, root, new byte[] {1}, Optional.of(longUntil), List.of(first), proof), "[0x01, 0x02 00..): not key 0x01 alone"));
    assertEquals(true, ok(Trie.verifyPrefix(SHA256, mode, root, longPrefix, List.of(), proof), "0x01 00..: no key"));
    assertEquals(false, ok(Trie.verifyPrefix(SHA256, mode, root, longPrefix, List.of(first), proof), "0x01 00..: not key 0x01"));
  }

  /** A claimed entry whose key or value the caller returns once, for the boundary's null check, and then as null. */
  private static final class Vanishing implements Map.Entry<byte[], Value> {
    private final byte[] key;
    private final Value value;
    private final boolean keyVanishes;
    private final AtomicInteger reads = new AtomicInteger();

    Vanishing(byte[] key, Value value, boolean keyVanishes) {
      this.key = key;
      this.value = value;
      this.keyVanishes = keyVanishes;
    }

    @Override
    public byte[] getKey() {
      return keyVanishes && reads.getAndIncrement() > 0 ? null : key;
    }

    @Override
    public Value getValue() {
      return !keyVanishes && reads.getAndIncrement() > 0 ? null : value;
    }

    @Override
    public Value setValue(Value v) {
      throw new UnsupportedOperationException("a claim is read, never written");
    }
  }

  /** The caller's claims as a list whose element at {@code vanishing} is there for the boundary's check, then null. */
  private static final class VanishingList extends AbstractList<Map.Entry<byte[], Value>> {
    private final List<Map.Entry<byte[], Value>> entries;
    private final int vanishing;
    private final AtomicInteger fetches = new AtomicInteger();

    VanishingList(List<Map.Entry<byte[], Value>> entries, int vanishing) {
      this.entries = entries;
      this.vanishing = vanishing;
    }

    @Override
    public Map.Entry<byte[], Value> get(int index) {
      return index == vanishing && fetches.getAndIncrement() > 0 ? null : entries.get(index);
    }

    @Override
    public int size() {
      return entries.size();
    }
  }

  @Test
  void aClaimNulledAfterTheBoundarysCheckIsATypeMismatch() {
    final Trie.KeyMode mode = ok(Trie.fixed(1), "fixed");
    final byte[] root = new byte[32];
    final Value one = Value.integer(1);
    final Map.Entry<byte[], Value> first = Map.entry(new byte[] {1}, one);
    final TrieError atRange = new TrieError.TypeMismatch(new SchemaReason.ArgumentType(HostType.KEY_VALUE, 5, OptionalLong.of(1)));
    final TrieError atPrefix = new TrieError.TypeMismatch(new SchemaReason.ArgumentType(HostType.KEY_VALUE, 4, OptionalLong.of(1)));
    assertEquals(atRange,
      err(Trie.verifyRange(SHA256, mode, root, new byte[0], Optional.empty(), List.of(first, new Vanishing(new byte[] {2}, one, false)), one), "a range: a value"));
    assertEquals(atRange,
      err(Trie.verifyRange(SHA256, mode, root, new byte[0], Optional.empty(), List.of(first, new Vanishing(new byte[] {2}, one, true)), one), "a range: a key"));
    assertEquals(atRange,
      err(Trie.verifyRange(SHA256, mode, root, new byte[0], Optional.empty(), new VanishingList(List.of(first, Map.entry(new byte[] {2}, one)), 1), one), "a range: an entry"));
    assertEquals(atPrefix,
      err(Trie.verifyPrefix(SHA256, mode, root, new byte[0], List.of(first, new Vanishing(new byte[] {2}, one, false)), one), "a prefix: a value"));
    assertEquals(atPrefix,
      err(Trie.verifyPrefix(SHA256, mode, root, new byte[0], List.of(first, new Vanishing(new byte[] {2}, one, true)), one), "a prefix: a key"));
    assertEquals(atPrefix,
      err(Trie.verifyPrefix(SHA256, mode, root, new byte[0], new VanishingList(List.of(first, Map.entry(new byte[] {2}, one)), 1), one), "a prefix: an entry"));
    assertEquals(new TrieError.InvalidKey(new TrieError.KeyReason.FixedLength(1, 2)),
      err(Trie.verifyRange(SHA256, mode, root, new byte[0], Optional.empty(), List.of(Map.entry(new byte[] {1, 2}, one), new Vanishing(new byte[] {2}, one, false)), one),
        "a refused claim before it stops the read"));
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
