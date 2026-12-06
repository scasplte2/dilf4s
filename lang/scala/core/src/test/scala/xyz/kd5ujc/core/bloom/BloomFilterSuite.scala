package xyz.kd5ujc.core.bloom

import scala.util.Random

import xyz.kd5ujc.core.canonical.CanonicalValue
import xyz.kd5ujc.core.hash.Sha256
import xyz.kd5ujc.test.fixture

import org.scalacheck.Gen
import scodec.bits.ByteVector
import weaver.SimpleIOSuite
import weaver.scalacheck.Checkers

object BloomFilterSuite extends SimpleIOSuite with Checkers {

  private val p = BloomParams.Ledger2048
  private val item: Gen[ByteVector] = Gen.listOf(Gen.choose(Byte.MinValue, Byte.MaxValue)).map(ByteVector(_))
  private val items: Gen[List[ByteVector]] = Gen.listOf(item).map(_.take(200))
  implicit private val showItems: cats.Show[List[ByteVector]] = cats.Show.show(_.map(_.toHex).mkString(","))
  implicit private val showItem: cats.Show[ByteVector] = cats.Show.show(_.toHex)
  implicit private val showTwo: cats.Show[(List[ByteVector], List[ByteVector])] = cats.Show.fromToString

  test("no false negatives") {
    forall(items) { xs =>
      val f = BloomFilter.of[Sha256](p, xs)
      expect(xs.forall(f.contains), "every inserted item must be reported")
    }
  }

  test("a value streamed into the hash sets the bits of its buffered encoding") {
    forall(xyz.kd5ujc.core.canonical.CanonicalGens.value(3)) { v =>
      val bytes = xyz.kd5ujc.core.canonical.BufferedCbor.encode(v)
      val f = BloomFilter.empty[Sha256](p)
      expect.same(Right(f.add(bytes)), f.addValue(v)).and(expect.same(Right(true), f.add(bytes).containsValue(v)))
    }
  }

  test("each item sets exactly k distinct bits") {
    forall(item)(x => expect.same(p.hashes.toLong, BloomFilter.empty[Sha256](p).add(x).setBits))
  }

  test("union is the filter of the union; insertion order is irrelevant") {
    forall(Gen.zip(items, items)) {
      case (a, b) =>
        val (fa, fb) = (BloomFilter.of[Sha256](p, a), BloomFilter.of[Sha256](p, b))
        expect
          .same(Right(BloomFilter.of[Sha256](p, a ++ b)), fa.union(fb))
          .and(expect.same(BloomFilter.of[Sha256](p, a ++ b), BloomFilter.of[Sha256](p, (a ++ b).reverse)))
    }
  }

  pureTest("the false-positive rate matches theory (n=500, m=2048, k=4)") {
    val rnd = new Random(20201121L)
    val inserted = List.fill(500)(ByteVector(rnd.nextBytes(32)))
    val probes = List.fill(20000)(ByteVector(rnd.nextBytes(33)))
    val f = BloomFilter.of[Sha256](p, inserted)
    val rate = probes.count(f.contains).toDouble / probes.size
    val theory = math.pow(1 - math.exp(-4.0 * 500 / 2048), 4) // ~0.151
    expect(math.abs(rate - theory) < 0.02, s"observed $rate vs theoretical $theory")
      .and(expect(math.abs(f.estimatedFalsePositiveRate - theory) < 0.02, s"fill estimate ${f.estimatedFalsePositiveRate}"))
  }

  pureTest("parameters are validated and mismatched filters do not combine") {
    val small = BloomParams(1024, 3).fixture
    expect
      .same(Left(BloomError.InvalidBits(1000, BloomParams.MinBits, BloomParams.MaxBits)), BloomParams(1000, 4))
      .and(expect.same(Left(BloomError.InvalidHashes(0, BloomParams.MaxHashes)), BloomParams(2048, 0)))
      .and(expect.same(Left(BloomError.Mismatch(p, small)), BloomFilter.empty[Sha256](p).union(BloomFilter.empty[Sha256](small))))
  }

  pureTest("a refused encoding never renders the values it was given") {
    val huge = xyz.kd5ujc.core.canonical.CanonicalGens.int((BigInt(1) << CanonicalValue.MaxIntegerBits) - 1)
    val fields = CanonicalValue.map(List("m" -> huge, "k" -> huge, "b" -> huge)).fixture
    expect
      .same(Left(BloomError.InvalidFields), BloomFilter.decode[Sha256](fields))
      .and(expect.same(Left(BloomError.InvalidShape), BloomFilter.decode[Sha256](huge)))
  }

  pureTest("an encoding's byte count is compared with m / 8 itself, never scaled by 8") {
    // 2^61 + 8 bytes, scaled by 8, wrap a Long to 64, the bits of a 64-bit filter: a lazy view, never allocated
    val bytes = ByteVector.low((1L << 61) + 8)
    val encoded =
      CanonicalValue.trustedMap(List("m" -> CanonicalValue.CInt(64), "k" -> CanonicalValue.CInt(1), "b" -> CanonicalValue.bytes(bytes)))
    expect.same(Left(BloomError.ByteLength(8, (1L << 61) + 8)), BloomFilter.decode[Sha256](encoded))
  }

  test("the canonical encoding round-trips") {
    forall(items) { xs =>
      val f = BloomFilter.of[Sha256](p, xs)
      expect.same(Right(f), BloomFilter.decode[Sha256](BloomFilter.encode(f)))
    }
  }

  pureTest("an empty filter contains nothing") {
    expect(!BloomFilter.empty[Sha256](p).contains(ByteVector(1, 2, 3))).and(expect(BloomFilter.empty[Sha256](p).isEmpty))
  }
}
