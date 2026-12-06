package xyz.kd5ujc.core.canonical

import xyz.kd5ujc.core.canonical.CanonicalValue._
import xyz.kd5ujc.test.fixture

import scodec.bits.ByteVector
import weaver.SimpleIOSuite
import weaver.scalacheck.Checkers

/** `Cbor.encodeWithin` and `Cbor.encode` at their limits (docs/specs/conformance.md §4). */
object EncodeWithinSuite extends SimpleIOSuite with Checkers {

  private def txt(s:  String): CanonicalValue = CanonicalValue.text(s).fixture
  private def arr(vs: CanonicalValue*): CanonicalValue = CanonicalValue.array(vs.toVector).fixture

  /** `[x, x]` nested `k` deep over `leaf`: weight about `2^k`, a few hundred bytes in memory. */
  private def doubled(leaf: CanonicalValue, k: Int): CanonicalValue = (1 to k).foldLeft(leaf)((x, _) => arr(x, x))

  /** Counts what reaches it: the bytes, and the calls. */
  final private case class Count(bytes: Long, calls: Long)

  private val counting: ByteSink[Count] = new ByteSink[Count] {
    def byte(s:  Count, b: Int): Count = Count(s.bytes + 1, s.calls + 1)
    def bytes(s: Count, b: FlatBytes): Count = Count(s.bytes + b.size, s.calls + 1)
  }

  private def counted(v: CanonicalValue, maxBytes: Long): Either[Cbor.TooLarge, Count] =
    Cbor.encodeInto(v, maxBytes, Count(0L, 0L))(using counting)

  // every kind of node, a text past ASCII, a wide integer and a rational, a map with keys to sort
  private val sample: CanonicalValue = arr(
    CNull,
    True,
    CanonicalGens.int(BigInt(2).pow(70)),
    CanonicalValue
      .number(xyz.kd5ujc.numerics.Ratio.of(BigInt(-7), BigInt(3)).fixture)
      .fixture,
    txt("é😀\u0000"),
    CBytes(ByteVector.fill(300)(7)),
    CanonicalValue.map(List("bb" -> CInt(1), "a" -> txt("x"))).fixture
  )

  pureTest("an encoding of exactly the limit is written; one byte under it is TooLarge with the limit") {
    val bytes = CanonicalGens.encoded(sample)
    expect
      .same(Right(bytes), Cbor.encodeWithin(sample, bytes.size))
      .and(expect.same(Left(Cbor.TooLarge((bytes.size - 1).toInt)), Cbor.encodeWithin(sample, bytes.size - 1)))
      .and(expect.same(Right(bytes.size), Cbor.encodedLengthWithin(sample, bytes.size)))
      .and(expect.same(Left(Cbor.TooLarge((bytes.size - 1).toInt)), Cbor.encodedLengthWithin(sample, bytes.size - 1)))
  }

  pureTest("a limit is applied from 0 to the ceiling: a negative one is 0, and none is above MaxEncodedBytes") {
    expect
      .same(Left(Cbor.TooLarge(0)), Cbor.encodeWithin(CNull, -1L))
      .and(expect.same(Left(Cbor.TooLarge(0)), Cbor.encodeWithin(CNull, 0L)))
      .and(expect.same(Right(ByteVector(0xf6)), Cbor.encodeWithin(CNull, Long.MaxValue)))
      .and(expect.same(Left(Cbor.TooLarge(Cbor.MaxEncodedBytes)), Cbor.encodeWithin(doubled(CNull, 62), Long.MaxValue)))
  }

  pureTest("the ceiling is the JVM's largest array, 2^31 - 9 bytes") {
    expect.same(Int.MaxValue.toLong - 8, Cbor.MaxEncodedBytes)
  }

  pureTest("encode refuses a value heavier than the ceiling as TooLarge, from its weight, before writing anything") {
    // weight 2^63 - 1 (saturated): encoding it would take longer than the universe has left, and the refusal is O(1)
    val heavy = doubled(txt("abc"), 70)
    expect
      .same(Left(Cbor.TooLarge(Cbor.MaxEncodedBytes)), Cbor.encode(heavy))
      .and(expect.same(Left(Cbor.TooLarge(Cbor.MaxEncodedBytes)), counted(heavy, Cbor.MaxEncodedBytes)))
      .and(expect.same(Left(Cbor.TooLarge(Cbor.MaxEncodedBytes)), Cbor.encodedLengthWithin(heavy, Long.MaxValue)))
  }

  pureTest("a refusal writes nothing, by weight or measured; an encoding within the limit is written once, whole") {
    // 2^32 - 1 weighs 1 and encodes to 5 bytes; a 1000-byte text weighs 1001 and encodes to 1003
    val wide = CInt((1L << 32) - 1)
    val long = txt("a" * 1000)
    expect
      .same(Left(Cbor.TooLarge(4)), counted(wide, 4L))
      .and(expect.same(Right(Count(5L, 5L)), counted(wide, 5L)))
      .and(expect.same(Left(Cbor.TooLarge(1002)), counted(long, 1002L)))
      .and(expect.same(Left(Cbor.TooLarge(1000)), counted(long, 1000L)))
      .and(expect.same(Right(1003L), counted(long, 1003L).map(_.bytes)))
      .and(expect.same(Left(Cbor.TooLarge(10)), counted(sample, 10L)))
  }

  pureTest("a host's lazy byte string of Long.MaxValue bytes weighs Long.MaxValue, and is refused before anything is written") {
    // its weight would wrap to Long.MinValue unsaturated, and pass every budget
    val lazyBytes = CBytes(ByteVector.low(Long.MaxValue))
    expect
      .same(Long.MaxValue, lazyBytes.weight)
      .and(expect.same(Left(Cbor.TooLarge(0)), Cbor.encodeWithin(lazyBytes, 0L)))
      .and(expect.same(Left(Cbor.TooLarge(0)), counted(lazyBytes, 0L)))
      .and(expect.same(Left(Cbor.TooLarge(Cbor.MaxEncodedBytes)), Cbor.encode(lazyBytes)))
      .and(expect.same(Left(Cbor.TooLarge(Cbor.MaxEncodedBytes)), Cbor.encode(arr(CNull, lazyBytes))))
      .and(expect.same(Left(CanonicalJson.RenderError.TooLarge(100)), CanonicalJson.renderSurfaceWithin(lazyBytes, 100L)))
  }

  pureTest("a byte string past the limit is never appended, however short the rest") {
    val trailing = arr(CNull, CBytes(ByteVector.fill(1 << 20)(1)))
    expect
      .same(Left(Cbor.TooLarge(1000)), counted(trailing, 1000L))
      .and(expect.same(Right(Count(7L + (1 << 20), 8L)), counted(trailing, 7L + (1 << 20))))
  }

  /**
   * Values whose encodings outgrow the first array `encodeWithin` writes into (the weight and a little more): 64-bit
   * integers weigh 1 and take 9 bytes, a rational of 4096-bit parts weighs 130 and takes over 1000, and a byte string
   * after them crosses into a later array. Each is written once into an array sized by its weight and once measured
   * first (a limit under 32 times the weight), into one of its exact length.
   */
  private val outgrowing: List[(String, CanonicalValue)] = {
    val wide = BigInt(2).pow(4096) - 1
    val rational = CanonicalValue.number(xyz.kd5ujc.numerics.Ratio.of(wide, wide - 1).fixture).fixture
    List(
      "1000 64-bit integers"         -> arr(Vector.fill(1000)(CInt(Long.MaxValue))*),
      "rationals of 4096-bit parts"  -> arr(Vector.fill(8)(rational)*),
      "integers, then a byte string" -> arr(CInt(Long.MinValue), CInt(Long.MaxValue), CBytes(ByteVector.fill(5000)(9)))
    )
  }

  pureTest("encodeWithin writes the oracle's bytes past its first array, and into an exact one when measured first") {
    outgrowing.foldLeft(success) {
      case (acc, (name, v)) =>
        val oracle = BufferedCbor.encode(v)
        acc
          .and(expect(oracle.size > v.weight + Filling.Slack, s"$name: ${oracle.size} bytes for weight ${v.weight}"))
          .and(expect(Cbor.encodeWithin(v, Cbor.MaxEncodedBytes) == Right(oracle), s"$name: sized by its weight"))
          .and(expect(v.weight > oracle.size / Cbor.EncodingPerWeight, s"$name: measured at a limit of its own length"))
          .and(expect(Cbor.encodeWithin(v, oracle.size) == Right(oracle), s"$name: measured first"))
    }
  }

  pureTest("nested arrays and maps, as deep as a value may be, are written as the oracle writes them") {
    // a container's last child is entered in its place, and one with children after it is kept above them (the
    // first level is a one-element array, so the empty array and map beside a deeper child never set the depth)
    val deep = (1 to CanonicalValue.MaxDepth).foldLeft[CanonicalValue](CInt(-1)) { (v, i) =>
      (i + 1) % 3 match {
        case 0 => CanonicalValue.map(List("k" -> v, "kk" -> EmptyMap)).fixture
        case 1 => arr(v, EmptyArray, EmptyMap)
        case _ => arr(v)
      }
    }
    expect.same(CanonicalValue.MaxDepth, deep.depth).and(expect.same(Right(BufferedCbor.encode(deep)), Cbor.encode(deep)))
  }

  pureTest("the measure reads containers in groups, whatever their number per level: it is the oracle's length") {
    // around one group's size and past it, as arrays and as maps, and a wide level of uneven depths
    val shared = CanonicalValue.map((1 to 20).map(k => s"k$k" -> arr(CInt(k.toLong), EmptyMap))).fixture
    val wide = arr(Vector.fill(1 << 16)(arr(CInt(0)))*)
    def deep(i: Int): CanonicalValue =
      (0 until i % 7).foldLeft[CanonicalValue](txt("x" * i)) { (v, d) =>
        if (d % 2 == 0) arr(v, CInt(i.toLong)) else CanonicalValue.map(List(s"k$d" -> v, "n" -> CNull)).fixture
      }
    val shapes = List(1, 15, 16, 17, 32, 33, 257).flatMap { n =>
      List(
        s"$n arrays of arrays" -> arr(Vector.fill(n)(arr(arr(CInt(1)), EmptyArray))*),
        s"$n maps of arrays"   -> CanonicalValue.map((1 to n).map(k => s"k$k" -> arr(arr(CBool(true))))).fixture
      )
    } ++ List(
      "1000 values of uneven depths" -> arr((0 until 1000).map(deep)*),
      // one map met 100 times: each is listed only when its group reads it
      "one map of 20 arrays, 100 times" -> arr(Vector.fill(100)(shared)*),
      // one wide array met 16 times: a full group is read before the rest of its siblings are met
      "one array of 65,536 one-element arrays, 16 times" -> arr(Vector.fill(16)(wide)*)
    )
    shapes.foldLeft(success) {
      case (acc, (name, v)) =>
        val length = BufferedCbor.encode(v).size
        acc
          .and(expect(Cbor.encodedLength(v) == length, s"$name: ${Cbor.encodedLength(v)} measured, $length encoded"))
          .and(expect(Cbor.encode(v) == Right(BufferedCbor.encode(v)), s"$name: written as the oracle writes it"))
    }
  }

  test("encodeWithin writes the oracle's bytes for generated values, sized by weight or measured") {
    forall(CanonicalGens.value(4)) { v =>
      val oracle = BufferedCbor.encode(v)
      expect
        .same(Right(oracle), Cbor.encodeWithin(v, Cbor.MaxEncodedBytes))
        .and(expect.same(Right(oracle), Cbor.encodeWithin(v, oracle.size)))
        .and(expect.same(oracle.size, Cbor.encodedLength(v)))
    }
  }

  pureTest("Filling keeps every byte across its arrays: single bytes, a byte string spanning several, an empty one") {
    val first = ByteVector.fill(10)(1)
    val spanning = ByteVector((0 until 300).map(_.toByte)*)
    val written = List[Filling => Filling](
      s => first.foldLeft(s)((f, b) => f.byte(b & 0xff)),
      s => Filling.bytes(s, FlatBytes(spanning), 0L),
      s => Filling.bytes(s, FlatBytes(ByteVector.empty), 0L),
      s => s.byte(0xab)
    ).foldLeft(Filling(1L))((s, w) => w(s)).written
    val exact = Filling.bytes(Filling(4L), FlatBytes(ByteVector(1, 2, 3, 4)), 0L).written
    expect
      .same(first ++ spanning :+ 0xab.toByte, written)
      .and(expect(FlatBytes.isFlat(written), "joined into one array"))
      .and(expect.same(ByteVector(1, 2, 3, 4), exact))
      .and(expect.same(ByteVector.empty, Filling(1L).written))
  }

  /** Every canonical encoding is at most `EncodingPerWeight` bytes per unit of weight, so a light value is never measured. */
  test("an encoding is at most EncodingPerWeight bytes per unit of its weight") {
    forall(CanonicalGens.value(3)) { v =>
      val length = CanonicalGens.encoded(v).size
      expect(length <= Cbor.EncodingPerWeight * v.weight, s"$length bytes for weight ${v.weight}")
    }
  }

  pureTest("the densest values are within EncodingPerWeight: the widest integer and rational, and short texts") {
    val widest = BigInt(2).pow(CanonicalValue.MaxIntegerBits) - 1
    val dense = List(
      "the widest integer"          -> CanonicalGens.int(widest),
      "the widest negative integer" -> CanonicalGens.int(-widest - 1),
      "a 65-bit integer"            -> CanonicalGens.int(BigInt(2).pow(64)),
      "a 64-bit integer"            -> CanonicalGens.int(BigInt(2).pow(64) - 1),
      "the widest rational" -> CanonicalValue
        .number(xyz.kd5ujc.numerics.Ratio.of(widest, widest - 1).fixture)
        .fixture,
      "2^32, a 9-byte head" -> CInt(1L << 32),
      "a 4-byte character"  -> txt("😀"),
      "an empty map"        -> EmptyMap
    )
    dense.foldLeft(success) {
      case (acc, (name, v)) =>
        val length = CanonicalGens.encoded(v).size
        acc.and(expect(length <= Cbor.EncodingPerWeight * v.weight, s"$name: $length bytes for weight ${v.weight}"))
    }
  }
}
