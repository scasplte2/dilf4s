package xyz.kd5ujc.core.canonical

import xyz.kd5ujc.core.canonical.CanonicalValue._
import xyz.kd5ujc.numerics.Ratio
import xyz.kd5ujc.test.fixture

import org.scalacheck.Gen
import scodec.bits.ByteVector
import weaver.SimpleIOSuite
import weaver.scalacheck.{CheckConfig, Checkers}

/**
 * `Cbor.encodeWithin` writes its encodings by a walk of its own, not through a sink: its bytes are the streamed walk's
 * (`Cbor.source`, which hashes stream) and the old encoder's (`BufferedCbor`), for values with every kind of node,
 * arrays past the length it reads by index, maps whose own order is the encoded keys' and maps whose order is not (by
 * length, and by code point where a surrogate meets a unit from U+E000), integers at every head width and past 64 bits,
 * and encodings that outgrow the array it starts in.
 */
object FlatEncodingSuite extends SimpleIOSuite with Checkers {

  override def checkConfig: CheckConfig = CheckConfig.default.withMinimumSuccessful(2000)

  private def txt(s:   String): CanonicalValue = CanonicalValue.text(s).fixture
  private def arr(vs:  Vector[CanonicalValue]): CanonicalValue = CanonicalValue.array(vs).fixture
  private def obj(kvs: Iterable[(String, CanonicalValue)]): CanonicalValue = CanonicalValue.map(kvs).fixture

  /** Code points either side of every UTF-8 width boundary and of the surrogate range. */
  private val keyChar: Gen[String] =
    Gen.oneOf(
      "a",
      "b",
      "z",
      "\u007f",
      "\u0080",
      "\u00e9",
      "\u07ff",
      "\u0800",
      "\ud7ff",
      "\ue000",
      "\uffff",
      "\ud800\udc00",
      "\ud83d\ude00",
      "\udbff\udfff"
    )

  /** Mostly short keys, of up to 4 characters, so lengths repeat and differ; some long enough to need two length bytes. */
  private val key: Gen[String] = Gen.frequency(
    9 -> Gen.choose(0, 4).flatMap(n => Gen.listOfN(n, keyChar).map(_.mkString)),
    1 -> Gen.choose(250, 300).flatMap(n => Gen.listOfN(n, keyChar).map(_.mkString))
  )

  /** Integers at and either side of every head width, of a `Long`'s range, and past 64 bits to 4096, of both signs. */
  private val integer: Gen[BigInt] = {
    val edges = List(0L, 23L, 24L, 255L, 256L, 65535L, 65536L, (1L << 32) - 1, 1L << 32, Long.MaxValue).map(BigInt(_))
    val wide =
      List(BigInt(1) << 63, BigInt(1) << 64, (BigInt(1) << 64) - 1, (BigInt(1) << 64) + 1, BigInt(1) << 4095, (BigInt(1) << 4096) - 1)
    Gen.oneOf(
      Gen.oneOf(edges ++ wide).flatMap(n => Gen.oneOf(n, -n, -n - 1)),
      CanonicalGens.bigInt,
      Gen
        .choose(65, 4096)
        .flatMap(bits => Gen.long.map(seed => BigInt(bits, new scala.util.Random(seed))))
        .flatMap(n => Gen.oneOf(n, -n - 1))
    )
  }

  private val scalar: Gen[CanonicalValue] = Gen.frequency(
    1 -> Gen.const(CNull),
    1 -> Gen.oneOf(True, False),
    4 -> integer.map(CanonicalGens.int),
    1 -> CanonicalGens.ratio.map(r => CanonicalValue.number(r).fixture),
    2 -> Gen.choose(0, 40).flatMap(n => Gen.listOfN(n, keyChar)).map(cs => txt(cs.mkString)),
    1 -> Gen.choose(0, 300).flatMap(n => Gen.listOfN(n, Gen.choose(Byte.MinValue, Byte.MaxValue))).map(bs => CBytes(ByteVector(bs)))
  )

  /** A container's size: mostly a few, sometimes past 16 (the keys sorted by insertion) and 32 (the elements read by index). */
  private val size: Gen[Int] = Gen.frequency(8 -> Gen.choose(0, 4), 1 -> Gen.choose(15, 40))

  private def value(depth: Int): Gen[CanonicalValue] =
    if (depth <= 0) scalar
    else
      Gen.frequency(
        3 -> scalar,
        1 -> size.flatMap(Gen.listOfN(_, value(depth - 1))).map(vs => arr(vs.toVector)),
        1 -> size.flatMap(Gen.listOfN(_, Gen.zip(key, value(depth - 1)))).map(kvs => obj(kvs.toMap))
      )

  /** The three encoders' bytes for `v`, each named. */
  private def agree(v: CanonicalValue) = {
    val oracle = BufferedCbor.encode(v)
    expect
      .same(Right(oracle), Cbor.encodeWithin(v, Cbor.MaxEncodedBytes))
      .and(expect.same(Right(oracle), Cbor.source(v).map(_.toByteVector)))
      .and(expect.same(Right(oracle.size), Cbor.encodedLengthWithin(v, Cbor.MaxEncodedBytes)))
  }

  test("encodeWithin writes the streamed walk's bytes and the old encoder's, for values of every kind") {
    forall(value(3))(agree)
  }

  test("a map of many keys encodes as the old encoder, which sorted the encoded keys") {
    forall(Gen.choose(0, 300).flatMap(Gen.listOfN(_, key))) { keys =>
      agree(obj(keys.zipWithIndex.map { case (k, i) => k -> CInt(i.toLong) }.toMap))
    }
  }

  pureTest("maps whose own order is not the encoded keys': by length, by code point, and both, few and many keys") {
    // "\ue000a" and "\ud83d\ude00" are 4 UTF-8 bytes each: a map orders the surrogate first, code-point order the other way
    val surrogate = List("\ue000a" -> CInt(1), "\ud83d\ude00" -> CInt(2))
    val byLength = List("aa" -> CInt(1), "b" -> CInt(2))
    // lengths of each width the radix sort takes a pass for (under 2^8, 2^16 and 2^24 bytes), in a map's order before
    // twenty shorter keys: past the keys sorted by insertion
    val passes = List(1, 255, 256, 65535, 65536, 70000).map(n => ("a" * n) -> CInt(n.toLong)) ++
      (0 until 20).map(i => s"b$i" -> CInt(i.toLong))
    val many = (0 until 1000).map(i => ("k" * (1 + i % 7)) + i.toString -> CInt(i.toLong))
    val mixed = (0 until 40).map(i => (if (i % 2 == 0) "\ue000" else "\ud83d\ude00") + ("x" * (i % 5)) + i.toString -> CInt(i.toLong))
    List(surrogate, byLength, surrogate ++ byLength, passes, many, mixed).map(obj).foldLeft(success)((acc, m) => acc.and(agree(m)))
  }

  pureTest("arrays of every length around the one read by index, and nested maps that each need sorting") {
    val arrays = List(0, 1, 31, 32, 33, 64, 1025).map(n => arr(Vector.tabulate(n)(i => CInt(i.toLong))))
    // every level's map is out of order, and holds the level below under its first key
    val nested = (1 to 60).foldLeft[CanonicalValue](CNull)((v, _) => obj(List("aa" -> v, "b" -> CInt(1))))
    (nested :: arrays).foldLeft(success)((acc, v) => acc.and(agree(v)))
  }

  pureTest("encodings that outgrow the array sized by the weight: heads and numbers written across its end") {
    val wide = BigInt(2).pow(4096) - 1
    val rational = CanonicalValue.number(Ratio.of(wide, wide - 1).fixture).fixture
    val values = List(
      arr(Vector.fill(1000)(CInt(Long.MaxValue))),
      arr(Vector.fill(8)(rational)),
      arr(Vector.tabulate(300)(i => CanonicalGens.int((BigInt(1) << (64 + i)) + i))),
      obj((0 until 200).map(i => ("k" * (i % 3 + 1)) + i -> CanonicalGens.int(-(BigInt(1) << (100 + i)))))
    )
    values.foldLeft(success) { (acc, v) =>
      val oracle = BufferedCbor.encode(v)
      acc
        .and(expect(oracle.size > v.weight + Filling.Slack, s"${oracle.size} bytes for weight ${v.weight}"))
        .and(agree(v))
        .and(expect.same(Right(oracle), Cbor.encodeWithin(v, oracle.size)))
    }
  }
}
