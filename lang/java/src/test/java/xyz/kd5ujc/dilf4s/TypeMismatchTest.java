package xyz.kd5ujc.dilf4s;

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static xyz.kd5ujc.dilf4s.V.err;

import java.math.BigInteger;
import java.util.AbstractMap;
import java.util.AbstractSequentialList;
import java.util.Arrays;
import java.util.HashMap;
import java.util.List;
import java.util.ListIterator;
import java.util.Map;
import java.util.OptionalLong;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.stream.IntStream;

import org.junit.jupiter.api.Test;

import xyz.kd5ujc.dilf4s.error.CanonicalError;
import xyz.kd5ujc.dilf4s.error.CryptoCause;
import xyz.kd5ujc.dilf4s.error.CryptoError;
import xyz.kd5ujc.dilf4s.error.EncodeError;
import xyz.kd5ujc.dilf4s.error.Groth16Error;
import xyz.kd5ujc.dilf4s.error.HashError;
import xyz.kd5ujc.dilf4s.error.HostType;
import xyz.kd5ujc.dilf4s.error.JlvmError;
import xyz.kd5ujc.dilf4s.error.KesError;
import xyz.kd5ujc.dilf4s.error.KeyError;
import xyz.kd5ujc.dilf4s.error.MerkleError;
import xyz.kd5ujc.dilf4s.error.NumberError;
import xyz.kd5ujc.dilf4s.error.PoseidonError;
import xyz.kd5ujc.dilf4s.error.PoseidonMerkleError;
import xyz.kd5ujc.dilf4s.error.RenderError;
import xyz.kd5ujc.dilf4s.error.SchemaReason;
import xyz.kd5ujc.dilf4s.error.SigmaError;
import xyz.kd5ujc.dilf4s.error.StateKeyError;
import xyz.kd5ujc.dilf4s.error.TrieError;
import xyz.kd5ujc.dilf4s.error.VersionedTrieError;
import xyz.kd5ujc.dilf4s.error.VrfError;
import xyz.kd5ujc.dilf4s.error.ZkError;

/**
 * What a {@code TypeMismatch} names past the null arguments {@code NeverThrowsTest} passes, as the schema's
 * {@code ArgumentType}: a null element of a list argument names the element's host type, the argument's position and
 * the element's index; a null component of a record, or a null key or value of a map, names the argument's own host
 * type and position, with no element; every argument itself is checked first. The canonical family's mismatches that
 * are not nulls are typed. Each family's records carry its own kinds.
 */
public class TypeMismatchTest {

  private static final Hashing.Algorithm SHA256 = Hashing.Algorithm.SHA_256;

  private static <K, V> Map.Entry<K, V> entry(K key, V value) {
    return new AbstractMap.SimpleEntry<>(key, value);
  }

  private static Map<String, Value> withNullValue() {
    final Map<String, Value> m = new HashMap<>();
    m.put("a", null);
    return m;
  }

  /** A word list of the right length, 2,048, but for one null word: only the null is wrong with it. */
  private static List<String> wordsWithANull() {
    final List<String> words = new java.util.ArrayList<>(IntStream.range(0, 2048).mapToObj(i -> "w" + i).toList());
    words.set(1000, null);
    return words;
  }

  /** The argument at {@code position}, of {@code expected}, refused as a whole. */
  private static SchemaReason.ArgumentType arg(HostType expected, long position) {
    return new SchemaReason.ArgumentType(expected, position, OptionalLong.empty());
  }

  /** The element at {@code index}, of {@code expected}, of the list argument at {@code position}. */
  private static SchemaReason.ArgumentType element(HostType expected, long position, long index) {
    return new SchemaReason.ArgumentType(expected, position, OptionalLong.of(index));
  }

  private static CanonicalError nullCanonical(SchemaReason.ArgumentType reason) {
    return new CanonicalError.TypeMismatch(reason);
  }

  @Test
  void aNullPartNamesItsArgument() {
    final Jlvm.Program program = V.ok(Jlvm.parse("1"), "program");
    assertAll(
      () -> assertEquals(nullCanonical(element(HostType.VALUE, 0, 1)), err(Value.array(Arrays.asList(Value.nul(), null)), "an array with a null item")),
      () -> assertEquals(nullCanonical(arg(HostType.MAP, 0)), err(Value.map(withNullValue()), "a map with a null value")),
      () -> assertEquals(
        new MerkleError.TypeMismatch(element(HostType.BYTES, 2, 1)),
        err(Merkle.root(Merkle.Profile.DILF4S, SHA256, Arrays.asList(new byte[32], null)), "a null leaf hash")
      ),
      () -> assertEquals(
        new MerkleError.TypeMismatch(arg(HostType.INCLUSION_PROOF, 4)),
        err(Merkle.verifyInclusion(Merkle.Profile.DILF4S, SHA256, new byte[32], new byte[32], new Merkle.InclusionProof(0, 1, Arrays.asList((byte[]) null))), "a null in a proof's path")
      ),
      () -> assertEquals(new ZkError.TypeMismatch(element(HostType.POINT_PAIR, 0, 0)), err(Zk.pairing(List.of(entry(new byte[64], (byte[]) null))), "a pair with a null G2 point")),
      () -> assertEquals(new KesError.TypeMismatch(arg(HostType.KES_CONSTRUCTION, 0)), err(Kes.shape(new Kes.Construction.Sum(null, 1)), "a construction with no hash")),
      () -> assertEquals(
        new KesError.TypeMismatch(arg(HostType.KES_KEY, 1)),
        err(Kes.evolve(new Kes.Construction.CardanoSum(1), new Kes.Key(null, 0, new byte[0])), "a key with no key bytes")
      ),
      () -> assertEquals(new KeyError.TypeMismatch(arg(HostType.EXTENDED_KEY, 0)), err(Icarus.derive(new Signing.ExtendedKey(null, new byte[32]), List.of()), "a root with no key")),
      () -> assertEquals(new KeyError.TypeMismatch(element(HostType.TEXT, 1, 1000)), err(Bip39.wordList(Bip39.Language.ENGLISH, wordsWithANull()), "a null word")),
      () -> assertEquals(
        new PoseidonMerkleError.TypeMismatch(arg(HostType.POSEIDON_MERKLE_PROOF, 0)),
        err(Poseidon.check(new Poseidon.MerkleProof(BigInteger.ZERO, null)), "a proof with no siblings")
      ),
      () -> assertEquals(
        new TrieError.TypeMismatch(element(HostType.KEY_VALUE_HASH, 2, 0)),
        err(Trie.root(SHA256, V.ok(Trie.fixed(2), "mode"), List.of(entry((byte[]) null, new byte[32]))), "an entry with a null key")
      ),
      () -> assertEquals(
        new VersionedTrieError.TypeMismatch(element(HostType.VERSION_ROOT, 6, 0)),
        err(VersionedTrie.verifyVersions(8, SHA256, new byte[32], Value.nul(), 0, OptionalLong.empty(), List.of(entry(0L, (byte[]) null))), "a claim with no root")
      ),
      () -> assertEquals(
        new JlvmError.TypeMismatch(arg(HostType.MAP, 3)),
        err(Jlvm.evaluate(V.backends(), program, Value.nul(), withNullValue(), Jlvm.DEFAULT_GAS_LIMIT), "a binding with a null value")
      )
    );
  }

  /**
   * A list argument's null element by its index and the element's own host type, after the fixed-cost checks; a null
   * component of a record by the record's type and no element, a list inside a record included.
   */
  @Test
  void aNullElementIsNamedByItsIndex() {
    final Hashing.Algorithm sha = SHA256;
    final Trie.KeyMode mode = V.ok(Trie.fixed(2), "mode");
    final List<Map.Entry<byte[], Value>> claims = Arrays.asList(entry(new byte[2], Value.nul()), entry(new byte[2], (Value) null));
    assertAll(
      () -> assertEquals(
        new CryptoError.TypeMismatch(element(HostType.BYTES, 1, 2)),
        err(Bls.aggregate(V.backends(), Arrays.asList(new byte[96], new byte[96], null)), "a null third signature")
      ),
      () -> assertEquals(
        new CryptoError.TypeMismatch(element(HostType.MAP_ENTRY, 1, 0)),
        err(Bls.aggregateVerify(V.backends(), Arrays.asList((Map.Entry<byte[], byte[]>) null), new byte[96]), "a null pair")
      ),
      () -> assertEquals(
        new KeyError.TypeMismatch(element(HostType.CHILD_INDEX, 1, 1)),
        err(Signing.slip10Ed25519(new byte[32], Arrays.asList(new Signing.ChildIndex(0, true), null)), "a null second step")
      ),
      () -> assertEquals(new PoseidonError.TypeMismatch(element(HostType.INTEGER, 0, 1)), err(Poseidon.hash(Arrays.asList(BigInteger.ONE, null)), "a null input")),
      () -> assertEquals(
        new PoseidonMerkleError.TypeMismatch(element(HostType.POSITIONED_LEAF, 1, 1)),
        err(Poseidon.treeRoot(1, Arrays.asList(entry(BigInteger.ZERO, BigInteger.ONE), entry(BigInteger.ONE, (BigInteger) null))), "an entry with no leaf")
      ),
      () -> assertEquals(
        new PoseidonMerkleError.TypeMismatch(arg(HostType.POSEIDON_MERKLE_PROOF, 1)),
        err(Poseidon.verifyInclusion(BigInteger.ONE, new Poseidon.MerkleProof(BigInteger.ZERO, Arrays.asList(BigInteger.ONE, null)), BigInteger.ONE, 2), "a null sibling")
      ),
      () -> assertEquals(
        new TrieError.TypeMismatch(element(HostType.KEY_VALUE, 4, 1)),
        err(Trie.verifyPrefix(sha, mode, new byte[32], new byte[0], claims, Value.nul()), "a claim with no value")
      ),
      () -> assertEquals(
        new MerkleError.TypeMismatch(arg(HostType.CONSISTENCY_PROOF, 1)),
        err(Merkle.encode(sha, new Merkle.ConsistencyProof(1, 2, Arrays.asList(new byte[32], null))), "a null in a consistency path")
      )
    );
  }

  /** A sequential list (no random access) that counts the elements read from it. */
  private static final class Counted<T> extends AbstractSequentialList<T> {
    private final List<T> items;
    private final AtomicInteger read = new AtomicInteger();

    Counted(List<T> items) {
      this.items = items;
    }

    @Override
    public int size() {
      return items.size();
    }

    @Override
    public ListIterator<T> listIterator(int index) {
      final ListIterator<T> it = items.listIterator(index);
      return new ListIterator<T>() {
        @Override public boolean hasNext() { return it.hasNext(); }
        @Override public T next() { read.incrementAndGet(); return it.next(); }
        @Override public boolean hasPrevious() { return it.hasPrevious(); }
        @Override public T previous() { read.incrementAndGet(); return it.previous(); }
        @Override public int nextIndex() { return it.nextIndex(); }
        @Override public int previousIndex() { return it.previousIndex(); }
        @Override public void remove() { it.remove(); }
        @Override public void set(T t) { it.set(t); }
        @Override public void add(T t) { it.add(t); }
      };
    }
  }

  /** A null element of a sequential list is found in one pass that ends there: nothing past it is read or copied. */
  @Test
  void aNullElementEndsTheWalk() {
    final Counted<BigInteger> first = new Counted<>(Arrays.asList(null, BigInteger.ONE, BigInteger.TWO, BigInteger.TEN));
    final Counted<BigInteger> third = new Counted<>(Arrays.asList(BigInteger.ONE, BigInteger.TWO, null, BigInteger.TEN));
    assertAll(
      () -> assertEquals(new PoseidonError.TypeMismatch(element(HostType.INTEGER, 0, 0)), err(Poseidon.hash(first), "a null first input")),
      () -> assertEquals(1, first.read.get(), "only the null first input is read"),
      () -> assertEquals(new PoseidonError.TypeMismatch(element(HostType.INTEGER, 0, 2)), err(Poseidon.hash(third), "a null third input")),
      () -> assertEquals(3, third.read.get(), "the inputs up to the null third are read, once each")
    );
  }

  @Test
  void everyArgumentIsCheckedBeforeAnyPart() {
    assertAll(
      // the root holds a null key and the path is null: the path, an argument, is named before the root's part
      () -> assertEquals(new KeyError.TypeMismatch(arg(HostType.ARRAY, 1)), err(Icarus.derive(new Signing.ExtendedKey(null, new byte[32]), null), "a null path")),
      // a construction with no hash and a null seed: the seed first
      () -> assertEquals(new KesError.TypeMismatch(arg(HostType.BYTES, 1)), err(Kes.generate(new Kes.Construction.Sum(null, 1), null), "a null seed")),
      // a proof with no siblings, and a null root after it: the root first
      () -> assertEquals(
        new PoseidonMerkleError.TypeMismatch(arg(HostType.INTEGER, 2)),
        err(Poseidon.verifyInclusion(BigInteger.ONE, new Poseidon.MerkleProof(BigInteger.ZERO, null), null, 1), "a null root")
      )
    );
  }

  /**
   * Two faults, one a null element: the call's fixed-cost check on sizes and widths wins, before any element is read.
   * The widths and the word count, whose refusals hold the reference's rendered reasons, are pinned in
   * {@code PrecedenceSuite}, against refusals built from the reference's own cases.
   */
  @Test
  void aFixedCostCheckPrecedesTheWalk() {
    final List<byte[]> nullPath = Arrays.asList((byte[]) null);
    final List<BigInteger> nullSiblings = Arrays.asList(BigInteger.ONE, null);
    final List<Map.Entry<BigInteger, BigInteger>> nullEntries = Arrays.asList(entry(BigInteger.ONE, BigInteger.ONE), null);
    assertAll(
      () -> assertEquals(new PoseidonError.InputCount(5, 4), err(Poseidon.hash(Arrays.asList(BigInteger.ONE, null, BigInteger.ONE, BigInteger.ONE, BigInteger.ONE)), "five inputs")),
      () -> assertEquals(
        new PoseidonMerkleError.DepthMismatch(3, 2),
        err(Poseidon.verifyInclusion(BigInteger.ONE, new Poseidon.MerkleProof(BigInteger.ZERO, nullSiblings), BigInteger.ONE, 3), "a path of two for depth 3")
      ),
      () -> assertEquals(
        new PoseidonMerkleError.Depth(false, 0),
        err(Poseidon.verifyAbsence(new Poseidon.MerkleProof(BigInteger.ZERO, nullSiblings), BigInteger.ONE, 0), "depth 0")
      ),
      () -> assertEquals(new PoseidonMerkleError.Depth(false, 0), err(Poseidon.treeRoot(0, nullEntries), "a tree of depth 0")),
      () -> assertEquals(new PoseidonMerkleError.Depth(false, 0), err(Poseidon.treeProof(0, nullEntries, BigInteger.ONE), "a proof in a tree of depth 0")),
      () -> assertEquals(new PoseidonMerkleError.Position(false, 2, 1), err(Poseidon.treeProof(1, nullEntries, BigInteger.TWO), "position 2 of depth 1")),
      () -> assertEquals(
        new MerkleError.IndexOutOfRange(BigInteger.TWO, BigInteger.ONE),
        err(Merkle.verifyInclusion(Merkle.Profile.DILF4S, SHA256, new byte[32], new byte[32], new Merkle.InclusionProof(2, 1, nullPath)), "index 2 of size 1")
      ),
      () -> assertEquals(
        new MerkleError.InvalidSizes(BigInteger.valueOf(3), BigInteger.TWO),
        err(Merkle.verifyConsistency(Merkle.Profile.DILF4S, SHA256, new byte[32], new byte[32], new Merkle.ConsistencyProof(3, 2, nullPath)), "old size 3 of 2")
      ),
      () -> assertEquals(
        new MerkleError.IndexOutOfRange(BigInteger.valueOf(5), BigInteger.ONE),
        err(Merkle.inclusionProof(Merkle.Profile.DILF4S, SHA256, nullPath, 5), "index 5 of one leaf")
      ),
      () -> assertEquals(
        new MerkleError.InvalidSizes(BigInteger.TWO, BigInteger.ONE),
        err(Merkle.consistencyProof(Merkle.Profile.DILF4S, SHA256, nullPath, 2), "old size 2 of one leaf")
      )
    );
  }

  @Test
  void aZeroDenominatorIsDivisionByZero() {
    final NumberError e = err(Value.number(BigInteger.ONE, BigInteger.ZERO), "1/0");
    final BigInteger wide = BigInteger.ONE.shiftLeft(Value.MAX_INTEGER_BITS);
    assertAll(
      () -> assertEquals(new NumberError.DivisionByZero(), e),
      () -> assertEquals(NumberError.Kind.DIVISION_BY_ZERO, e.kind()),
      () -> assertEquals(new NumberError.IntegerTooWide(Value.MAX_INTEGER_BITS), err(Value.number(wide, BigInteger.ONE), "a wide integer")),
      () -> assertEquals(new NumberError.RationalTooWide(Value.MAX_RATIONAL_BITS), err(Value.number(BigInteger.ONE, wide.add(BigInteger.ONE)), "a wide rational")),
      () -> assertEquals(new NumberError.TypeMismatch(arg(HostType.INTEGER, 1)), err(Value.number(BigInteger.ONE, null), "a null denominator")),
      () -> assertEquals(
        List.of("DivisionByZero", "RationalTooWide", "IntegerTooWide", "TypeMismatch"),
        java.util.Arrays.stream(NumberError.Kind.values()).map(NumberError.Kind::wire).toList()
      )
    );
  }

  @Test
  void aScaleBoundOutsideItsRangeIsTheReferencesSchemaRefusal() {
    assertAll(
      () -> assertEquals(
        new CanonicalError.TypeMismatch(new SchemaReason.ScaleBound(-1, Json.MAX_SCALE)),
        err(Json.parse("1", -1), "a negative scale bound")
      ),
      () -> assertEquals(
        new CanonicalError.TypeMismatch(new SchemaReason.ScaleBound(Json.MAX_SCALE + 1, Json.MAX_SCALE)),
        err(Json.parse("1", Json.MAX_SCALE + 1), "a scale bound past the maximum")
      )
    );
  }

  @Test
  void aNullValueToRenderIsACanonicalMismatch() {
    assertEquals(new RenderError.Canonical(nullCanonical(arg(HostType.VALUE, 0))), err(Json.renderWithin(null, 1), "a null value"));
  }

  @Test
  void eachFamilysTypeMismatchHasItsFamilysKind() {
    final SchemaReason.ArgumentType a = arg(HostType.VALUE, 0);
    assertAll(
      () -> assertEquals(HashError.Kind.TYPE_MISMATCH, new HashError.TypeMismatch(a).kind()),
      () -> assertEquals(CryptoError.Kind.TYPE_MISMATCH, new CryptoError.TypeMismatch(a).kind()),
      () -> assertEquals(KeyError.Kind.TYPE_MISMATCH, new KeyError.TypeMismatch(a).kind()),
      () -> assertEquals(VrfError.Kind.TYPE_MISMATCH, new VrfError.TypeMismatch(a).kind()),
      () -> assertEquals(KesError.Kind.TYPE_MISMATCH, new KesError.TypeMismatch(a).kind()),
      () -> assertEquals(SigmaError.Kind.TYPE_MISMATCH, new SigmaError.TypeMismatch(a).kind()),
      () -> assertEquals(ZkError.Kind.TYPE_MISMATCH, new ZkError.TypeMismatch(a).kind()),
      () -> assertEquals(Groth16Error.Kind.TYPE_MISMATCH, new Groth16Error.TypeMismatch(a).kind()),
      () -> assertEquals(MerkleError.Kind.TYPE_MISMATCH, new MerkleError.TypeMismatch(a).kind()),
      () -> assertEquals(PoseidonError.Kind.TYPE_MISMATCH, new PoseidonError.TypeMismatch(a).kind()),
      () -> assertEquals(PoseidonMerkleError.Kind.TYPE_MISMATCH, new PoseidonMerkleError.TypeMismatch(a).kind()),
      () -> assertEquals(TrieError.Kind.TYPE_MISMATCH, new TrieError.TypeMismatch(a).kind()),
      () -> assertEquals(StateKeyError.Kind.TYPE_MISMATCH, new StateKeyError.TypeMismatch(a).kind()),
      () -> assertEquals(VersionedTrieError.Kind.TYPE_MISMATCH, new VersionedTrieError.TypeMismatch(a).kind()),
      () -> assertEquals(JlvmError.Kind.TYPE_MISMATCH, new JlvmError.TypeMismatch(a).kind()),
      () -> assertEquals(EncodeError.Kind.TYPE_MISMATCH, new EncodeError.TypeMismatch(a).kind()),
      () -> assertEquals(NumberError.Kind.TYPE_MISMATCH, new NumberError.TypeMismatch(a).kind()),
      () -> assertEquals(CanonicalError.Kind.TYPE_MISMATCH, nullCanonical(a).kind()),
      () -> assertEquals(EncodeError.Kind.TOO_LARGE, new EncodeError.TooLarge(1).kind()),
      () -> assertEquals(RenderError.Kind.TOO_LARGE, new RenderError.TooLarge(1).kind()),
      () -> assertEquals(RenderError.Kind.CANONICAL, new RenderError.Canonical(nullCanonical(a)).kind()),
      () -> assertEquals(CryptoCause.Kind.HASH, new CryptoCause.Hash(new HashError.TypeMismatch(a)).kind())
    );
  }
}
