package xyz.kd5ujc.dilf4s;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertArrayEquals;
import static org.junit.jupiter.api.Assertions.assertEquals;

import java.util.AbstractList;
import java.util.Arrays;
import java.util.List;
import java.util.Map;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.stream.IntStream;

import org.junit.jupiter.api.Test;

import xyz.kd5ujc.dilf4s.error.CryptoError;
import xyz.kd5ujc.dilf4s.error.HashError;
import xyz.kd5ujc.dilf4s.error.MerkleError;

/**
 * A caller's list is read once: each element, and each entry's key and value, are taken from it a single time, and
 * every check and copy reads what was taken. A list whose later reads give something else (null, or an array of
 * another width) is answered as its first read stands, never with an exception.
 */
final class CallerReadTest {

  private static final Hashing.Algorithm SHA256 = Hashing.Algorithm.SHA_256;

  /** A list whose element {@code i} is {@code first.get(i)} on its first read and {@code later.get(i)} after it. */
  private static final class Shifting<T> extends AbstractList<T> {
    private final List<T> first;
    private final List<T> later;
    private final AtomicInteger[] reads;

    Shifting(List<T> first, List<T> later) {
      this.first = first;
      this.later = later;
      this.reads = new AtomicInteger[first.size()];
      Arrays.setAll(reads, i -> new AtomicInteger());
    }

    @Override
    public T get(int i) {
      return reads[i].getAndIncrement() == 0 ? first.get(i) : later.get(i);
    }

    @Override
    public int size() {
      return first.size();
    }
  }

  /** An entry whose key and value are the first ones on their first read and null after it. */
  private static final class ShiftingEntry implements Map.Entry<byte[], byte[]> {
    private final byte[] key;
    private final byte[] value;
    private final AtomicInteger keyReads = new AtomicInteger();
    private final AtomicInteger valueReads = new AtomicInteger();

    ShiftingEntry(byte[] key, byte[] value) {
      this.key = key;
      this.value = value;
    }

    @Override
    public byte[] getKey() {
      return keyReads.getAndIncrement() == 0 ? key : null;
    }

    @Override
    public byte[] getValue() {
      return valueReads.getAndIncrement() == 0 ? value : null;
    }

    @Override
    public byte[] setValue(byte[] replaced) {
      throw new UnsupportedOperationException();
    }
  }

  /** {@code n} distinct 32-byte leaf hashes. */
  private static List<byte[]> hashes(int n) {
    return IntStream.range(0, n).mapToObj(i -> {
      final byte[] h = new byte[32];
      h[0] = (byte) i;
      return h;
    }).toList();
  }

  /** {@code n} nulls, as a list (which {@code List.of} cannot hold). */
  @SuppressWarnings("unchecked")
  private static <T> List<T> nulls(int n) {
    return Arrays.asList((T[]) new Object[n]);
  }

  @Test
  void aMerkleProducerReadsEachLeafHashOnce() {
    final List<byte[]> leaves = hashes(5);
    for (final Merkle.Profile profile : Merkle.Profile.values()) {
      final byte[] root = V.ok(Merkle.root(profile, SHA256, leaves), "root");
      final Merkle.InclusionProof inclusion = V.ok(Merkle.inclusionProof(profile, SHA256, leaves, 3), "inclusion");
      final Merkle.ConsistencyProof consistency = V.ok(Merkle.consistencyProof(profile, SHA256, leaves, 2), "consistency");
      assertAll(
        () -> assertArrayEquals(root, V.ok(Merkle.root(profile, SHA256, new Shifting<>(leaves, nulls(5))), "root"), "nulls on a second read"),
        () -> assertEquals(inclusion, V.ok(Merkle.inclusionProof(profile, SHA256, new Shifting<>(leaves, nulls(5)), 3), "inclusion"), "an inclusion proof"),
        () -> assertEquals(consistency, V.ok(Merkle.consistencyProof(profile, SHA256, new Shifting<>(leaves, nulls(5)), 2), "consistency"), "a consistency proof"),
        () -> assertArrayEquals(root, V.ok(Merkle.root(profile, SHA256, new Shifting<>(leaves, Arrays.asList(new byte[1], new byte[1], new byte[1], new byte[1], new byte[1]))), "root"), "short hashes on a second read")
      );
    }
  }

  /** The first read decides the refusal too: a short hash first read is refused by its width, whatever a second read gives. */
  @Test
  void aMerkleProducerRefusesWhatItFirstRead() {
    final List<byte[]> leaves = hashes(3);
    final List<byte[]> shortSecond = Arrays.asList(leaves.get(0), new byte[31], leaves.get(2));
    final MerkleError expected = new MerkleError.Encoding(new MerkleError.EncodingReason.InvalidDigest(
      new MerkleError.DigestSubject.LeafHashes(1), new HashError.InvalidLength(Hashing.Algorithm.SHA_256, 32, 31)));
    assertAll(
      () -> assertEquals(expected, V.err(Merkle.root(Merkle.Profile.DILF4S, SHA256, new Shifting<>(shortSecond, leaves)), "root")),
      () -> assertEquals(expected, V.err(Merkle.inclusionProof(Merkle.Profile.DILF4S, SHA256, new Shifting<>(shortSecond, leaves), 0), "inclusion")),
      () -> assertEquals(expected, V.err(Merkle.consistencyProof(Merkle.Profile.DILF4S, SHA256, new Shifting<>(shortSecond, leaves), 1), "consistency"))
    );
  }

  @Test
  void aBlsAggregateReadsEachKeySignatureAndMessageOnce() {
    final Backends b = V.backends();
    final Signing.KeyPair one = V.ok(Bls.fromSeed(b, new byte[32]), "one");
    final byte[] seed = new byte[32];
    seed[0] = 1;
    final Signing.KeyPair two = V.ok(Bls.fromSeed(b, seed), "two");
    final byte[] m1 = {1};
    final byte[] m2 = {2};
    final byte[] s1 = V.ok(Bls.sign(b, one.signingKey(), m1), "s1");
    final byte[] s2 = V.ok(Bls.sign(b, two.signingKey(), m2), "s2");
    final byte[] both = V.ok(Bls.aggregate(b, List.of(s1, s2)), "aggregate");
    final byte[] sameMessage = V.ok(Bls.aggregate(b, List.of(V.ok(Bls.sign(b, one.signingKey(), m1), "one"), V.ok(Bls.sign(b, two.signingKey(), m1), "two"))), "fast");
    final List<Map.Entry<byte[], byte[]>> pairs = List.of(new ShiftingEntry(one.verifyingKey(), m1), new ShiftingEntry(two.verifyingKey(), m2));
    assertAll(
      () -> assertArrayEquals(both, V.ok(Bls.aggregate(b, new Shifting<>(List.of(s1, s2), nulls(2))), "aggregate"), "signatures read once"),
      () -> assertEquals(true, V.ok(Bls.fastAggregateVerify(b, new Shifting<>(List.of(one.verifyingKey(), two.verifyingKey()), nulls(2)), m1, sameMessage), "fast"), "keys read once"),
      () -> assertEquals(true, V.ok(Bls.aggregateVerify(b, new Shifting<>(pairs, nulls(2)), both), "pairs"), "entries, keys and messages read once")
    );
  }

  /** A key of another width on its first read is refused by that width, whatever a second read gives. */
  @Test
  void aBlsAggregateRefusesWhatItFirstRead() {
    final Backends b = V.backends();
    final byte[] key = V.ok(Bls.fromSeed(b, new byte[32]), "key").verifyingKey();
    final CryptoError width = V.err(Bls.fastAggregateVerify(b, List.of(new byte[47]), new byte[0], new byte[96]), "a short key");
    assertAll(
      () -> assertEquals(width, V.err(Bls.fastAggregateVerify(b, new Shifting<>(List.of(new byte[47]), List.of(key)), new byte[0], new byte[96]), "fast")),
      () -> assertEquals(width, V.err(Bls.aggregateVerify(b, List.of(new ShiftingEntry(new byte[47], new byte[0])), new byte[96]), "pairs"))
    );
  }
}
