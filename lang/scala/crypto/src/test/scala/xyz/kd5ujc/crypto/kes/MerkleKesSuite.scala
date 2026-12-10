package xyz.kd5ujc.crypto.kes

import cats.syntax.all._

import xyz.kd5ujc.core.hash.{Blake2b256, DomainTag, Hasher, Sha256, Sha3_512}

import org.scalacheck.Gen
import scodec.bits.{ByteVector, hex}
import weaver.SimpleIOSuite
import weaver.scalacheck.Checkers

object MerkleKesSuite extends SimpleIOSuite with Checkers {

  private val seed: Gen[ByteVector] = Gen.listOfN(32, Gen.choose(Byte.MinValue, Byte.MaxValue)).map(ByteVector(_))
  implicit private val showBytes: cats.Show[ByteVector] = cats.Show.show(_.toHex)

  /** Every seed a tree holds: its live leaf's and each pending right subtree's. */
  private def seedsOf(t: MerkleKes.Tree): List[ByteVector] = t match {
    case MerkleKes.Leaf(s, _)                  => s.toList
    case MerkleKes.Node(active, pending, _, _) => pending.toList ++ seedsOf(active)
  }

  /** What a tree may show: each node's two subtree roots and the active leaf's verification key. */
  private def publicPartsOf(t: MerkleKes.Tree): List[ByteVector] = t match {
    case MerkleKes.Leaf(_, vk)           => List(vk)
    case MerkleKes.Node(active, _, l, r) => l :: r :: publicPartsOf(active)
  }

  test("a tree renders its public roots and none of its seeds, at every period") {
    val ops = new MerkleKesOps[Blake2b256](KesLeaf.ed25519)
    val height = 3
    forall(seed) { s =>
      val trees = List.unfold((Option(ops.gen(s, height)), 0L)) {
        case (Some(t), period) => Some((t, (ops.evolve(t, height, period).toOption, period + 1)))
        case (None, _)         => None
      }
      val erased = MerkleKes.eraseActiveLeaf(trees.head)
      expect
        .same(1 << height, trees.size)
        // one pending seed per level and the live leaf's at period 0; the live leaf's alone at the last
        .and(expect.same(List(height + 1, 1), List(seedsOf(trees.head).size, seedsOf(trees.last).size)))
        .and((erased :: trees).foldMap { t =>
          val rendered = t.toString
          val held = seedsOf(t)
          expect(!rendered.contains(s.toHex), "the root seed")
            .and(expect(held.forall(x => !rendered.contains(x.toHex)), s"a held seed in $rendered"))
            // no 8-byte window of any held seed either
            .and(expect(held.forall(_.toHex.sliding(16, 2).forall(!rendered.contains(_))), s"part of a held seed in $rendered"))
            .and(expect.same(held.size, "<redacted>".r.findAllIn(rendered).size))
            .and(expect(publicPartsOf(t).forall(x => rendered.contains(x.toHex)), s"a public part is missing from $rendered"))
        })
        .and(expect(erased.toString.contains("seed=<erased>"), "an erased leaf says so"))
    }
  }

  private def sumLaws[H: Hasher](name: String, height: Int) = {
    val kes = KesSum[H](height).toOption.get
    test(s"KesSum[$name] height $height: every period signs, verifies only there, and round-trips its encoding") {
      forall(seed) { s =>
        val k0 = kes.generate(s).toOption.get
        val vk = kes.verifyingKey(k0)
        val keys = List.unfold(Option(k0))(_.map(k => (k, kes.evolve(k).toOption)))
        expect
          .same(kes.totalPeriods.toInt, keys.size)
          .and(expect.same(Hasher[H].outputSize, vk.size))
          .and(keys.foldMap { k =>
            val sig = kes.sign(k, hex"beef").toOption.get
            expect
              .same(kes.signatureLength, sig.size)
              .and(expect.same(kes.keyLength, k.bytes.size))
              .and(expect.same(Right(true), kes.verify(vk, k.period, hex"beef", sig)))
              .and(
                expect(
                  (0L until kes.totalPeriods).filterNot(_ == k.period).forall(p => kes.verify(vk, p, hex"beef", sig) == Right(false)),
                  "other periods"
                )
              )
              .and(expect.same(Right(false), kes.verify(vk, k.period, hex"beee", sig)))
              .and(expect.same(Right(k.bytes), kes.load(k.bytes, k.period).map(_.bytes)))
              .and(expect.same(kes.evolve(k).map(_.bytes), kes.load(k.bytes, k.period).flatMap(kes.evolve).map(_.bytes)))
          })
          .and(expect.same(Left(KesError.Exhausted(kes.totalPeriods - 1)), kes.evolve(keys.last)))
      }
    }
  }

  pureTest("a height-0 key from the all-zero seed loads: an active leaf is checked against its key, not by its bytes") {
    val kes = KesSum[Blake2b256](0).toOption.get
    val k = kes.generate(ByteVector.low(32)).toOption.get
    val loaded = kes.load(k.bytes, 0)
    expect
      .same(Right(k.bytes), loaded.map(_.bytes))
      .and(expect.same(Right(true), loaded.flatMap(l => kes.sign(l, hex"beef")).flatMap(kes.verify(kes.verifyingKey(k), 0, hex"beef", _))))
  }

  sumLaws[Blake2b256]("Blake2b-256", 3)
  sumLaws[Sha256]("SHA-256", 2)
  sumLaws[Sha3_512]("SHA3-512", 2)

  private def productLaws[H: Hasher](name: String, sup: Int, sub: Int) = {
    val kes = KesProduct[H](sup, sub).toOption.get
    test(s"KesProduct[$name] ($sup, $sub): every period signs, verifies only there, round-trips, and erases the super leaf") {
      forall(seed) { s =>
        val k0 = kes.generate(s).toOption.get
        val vk = kes.verifyingKey(k0)
        val keys = List.unfold(Option(k0))(_.map(k => (k, kes.evolve(k).toOption)))
        expect
          .same(kes.totalPeriods.toInt, keys.size)
          .and(keys.foldMap { k =>
            val sig = kes.sign(k, hex"beef").toOption.get
            expect
              .same(kes.signatureLength, sig.size)
              .and(expect.same(kes.keyLength, k.bytes.size))
              .and(expect(keys.forall(o => kes.verifyingKey(o) == vk), "fixed root"))
              .and(expect.same(Right(true), kes.verify(vk, k.period, hex"beef", sig)))
              .and(
                expect(
                  (0L until kes.totalPeriods).filterNot(_ == k.period).forall(p => kes.verify(vk, p, hex"beef", sig) == Right(false)),
                  "other periods"
                )
              )
              .and(expect.same(Right(k.bytes), kes.load(k.bytes, k.period).map(_.bytes)))
              .and(
                expect.same(
                  Left(KesError.InconsistentKey(KesError.Inconsistency.ErasedLeaf(KesError.TreeRole.Super))),
                  ops[H].sign(k.superTree, sup, k.period >> sub, hex"00", KesError.TreeRole.Super)
                )
              )
          })
          .and(expect.same(Left(KesError.Exhausted(kes.totalPeriods - 1)), kes.evolve(keys.last)))
      }
    }
  }

  private def ops[H: Hasher] = new MerkleKesOps[H](KesLeaf.ed25519)

  productLaws[Blake2b256]("Blake2b-256", 2, 2)
  productLaws[Sha3_512]("SHA3-512", 1, 2)
  productLaws[Blake2b256]("Blake2b-256", 0, 2)
  productLaws[Blake2b256]("Blake2b-256", 2, 0)

  pureTest("a product signature cannot be replayed as a sum signature of the super tree (tagged sub-root)") {
    val prod = KesProduct[Blake2b256](2, 1).toOption.get
    val k = prod.generate(ByteVector.fill(32)(4)).toOption.get
    val sig = prod.sign(k, hex"").toOption.get
    val superSig = sig.take(ops[Blake2b256].signatureLength(2))
    val subRoot = sig.slice(superSig.size, superSig.size + 32)
    val asSum = KesSum[Blake2b256](2).toOption.get
    expect
      .same(Right(false), asSum.verify(prod.verifyingKey(k), 0, subRoot, superSig))
      .and(expect.same(Right(true), asSum.verify(prod.verifyingKey(k), 0, ops[Blake2b256].productMessage(subRoot), superSig)))
  }

  pureTest("corrupted keys are refused on load or when their right half activates") {
    val kes = KesSum[Blake2b256](2).toOption.get
    val k = kes.generate(ByteVector.fill(32)(7)).toOption.get
    val b = k.bytes
    // layout (height 2): [leaf(64) || seed1(32) || l1 || r1] || seed2(32) || l2 || r2; the top seed is at 160
    val badLeaf = b.update(0, (b(0) ^ 1).toByte)
    val badTopSeed = b.update(160L, (b(160L) ^ 1).toByte)
    val k1 = kes.load(badTopSeed, 0).flatMap(kes.evolve)
    def inconsistent(r: KesError.Inconsistency) = Left(KesError.InconsistentKey(r))
    expect
      .same(inconsistent(KesError.Inconsistency.LeafKey), kes.load(badLeaf, 0))
      // pending seeds at a later period
      .and(expect.same(inconsistent(KesError.Inconsistency.RightSeedState(2, 2)), kes.load(b, 2)))
      // a corrupted right seed is caught when its half activates
      .and(expect.same(inconsistent(KesError.Inconsistency.RightSeed(2)), k1.flatMap(kes.evolve)))
      .and(expect.same(Left(KesError.Malformed(KesError.MalformedReason.Height(31, 30))), KesSum[Blake2b256](31)))
      .and(
        expect.same(Left(KesError.PeriodOutOfRange(4, 0, 4)), kes.verify(kes.verifyingKey(k), 4, hex"", kes.sign(k, hex"").toOption.get))
      )
  }

  pureTest("evolveTo jumps forward like repeated evolution and refuses the past") {
    val prod = KesProduct[Blake2b256](2, 2).toOption.get
    val k0 = prod.generate(ByteVector.fill(32)(3)).toOption.get
    val stepwise = (1 to 9).foldLeft(k0)((k, _) => prod.evolve(k).toOption.get)
    val sum = CardanoSumKes.Sum6
    val c0 = sum.generate(ByteVector.fill(32)(3)).toOption.get
    expect
      .same(Right(stepwise.bytes), prod.evolveTo(k0, 9).map(_.bytes))
      .and(expect.same(Left(KesError.PeriodOutOfRange(3, 9, 16)), prod.evolveTo(stepwise, 3)))
      .and(expect.same(Left(KesError.PeriodOutOfRange(16, 0, 16)), prod.evolveTo(k0, 16)))
      .and(expect.same(Right(63L), sum.evolveTo(c0, 63).map(_.period)))
  }

  pureTest("KES tags satisfy the tag grammar") {
    MerkleKes.Tags.foldMap(t => expect(DomainTag(t).isRight, t))
  }
}
