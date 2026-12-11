package xyz.kd5ujc.core.canonical

import xyz.kd5ujc.core.canonical.CanonicalValue._
import xyz.kd5ujc.numerics.Ratio
import xyz.kd5ujc.test.fixture

import org.scalacheck.Gen
import org.scalacheck.rng.Seed
import scodec.bits.ByteVector
import weaver.SimpleIOSuite
import weaver.scalacheck.{CheckConfig, Checkers}

/**
 * [[CanonicalValue.same]] against the case classes' derived equality (`==`), which it replaces in the JLVM, and against
 * the canonical encoding, which is the identity of a value: on pairs built apart that are equal, that differ in a few
 * places, that share parts, and that differ in kind.
 */
object SameSuite extends SimpleIOSuite with Checkers {

  override def checkConfig: CheckConfig = CheckConfig.default.withMinimumSuccessful(2000)

  private def t(s:     String): CText = CanonicalValue.text(s).fixture
  private def arr(vs:  CanonicalValue*): CArray = CanonicalValue.array(vs.toVector).fixture
  private def obj(kvs: (String, CanonicalValue)*): CMap = CanonicalValue.map(kvs.toVector).fixture
  private def rat(n:   BigInt, d: BigInt): CanonicalValue = CanonicalValue.number(Ratio.of(n, d).fixture).fixture

  /** A scalar equal to `s` but built again, so the two share no object (but `CNull`, of which there is one). */
  private def rebuilt(s: Scalar): CanonicalValue = s match {
    case CNull        => CNull
    case CBool(b)     => CBool(b)
    case CInt(n)      => CanonicalGens.int(BigInt(n.toByteArray))
    case CRational(r) => rat(BigInt(r.numerator.toByteArray), BigInt(r.denominator.toByteArray))
    case CText(x)     => t(new String(x.toCharArray))
    case CBytes(b)    => CBytes(ByteVector(b.toArray))
  }

  /**
   * Two values built apart, equal but where `change` (the chance at each node) replaces the second's node with another
   * value of a nearby shape: a scalar by another scalar, an array by one with an element more or fewer or changed, a map
   * by one with a key renamed. A change can leave the two equal by chance; the oracles decide.
   */
  private def twins(depth: Int, change: Double): Gen[(CanonicalValue, CanonicalValue)] = {
    val changed = Gen.prob(change)
    if (depth <= 0)
      Gen.zip(CanonicalGens.scalar, changed, CanonicalGens.scalar).map {
        case (s: Scalar, true, other) => (s, other)
        case (s: Scalar, false, _)    => (s, rebuilt(s))
        case (s, _, other)            => (s, other)
      }
    else
      Gen.frequency(
        3 -> twins(0, change),
        1 -> Gen.choose(0, 4).flatMap(Gen.listOfN(_, twins(depth - 1, change))).flatMap { pairs =>
          val (as, bs) = pairs.unzip
          Gen.zip(changed, Gen.choose(0, 2), CanonicalGens.scalar).map {
            case (true, 0, extra)                => (arr(as*), arr((bs :+ extra)*))
            case (true, 1, _) if bs.nonEmpty     => (arr(as*), arr(bs.init*))
            case (true, _, extra) if bs.nonEmpty => (arr(as*), arr((extra +: bs.tail)*))
            case _                               => (arr(as*), arr(bs*))
          }
        },
        1 -> Gen.choose(0, 4).flatMap(Gen.listOfN(_, Gen.zip(CanonicalGens.text, twins(depth - 1, change)))).flatMap { entries =>
          val unique = entries.groupBy(_._1).values.map(_.head).toList
          Gen.zip(changed, CanonicalGens.text).map {
            case (true, key) if unique.nonEmpty && !unique.exists(_._1 == key) =>
              (
                obj(unique.map { case (k, (a, _)) => k -> a }*),
                obj(((key -> unique.head._2._2) :: unique.tail.map { case (k, (_, b)) => k -> b })*)
              )
            case _ => (obj(unique.map { case (k, (a, _)) => k -> a }*), obj(unique.map { case (k, (_, b)) => k -> b }*))
          }
        }
      )
  }

  private def encoded(v: CanonicalValue): FlatBytes = CanonicalGens.encoded(v)

  private def agrees(a: CanonicalValue, b: CanonicalValue) = {
    val derived = a == b
    expect(CanonicalValue.same(a, b) == derived, s"same disagrees with the derived equality, which says $derived")
      .and(expect(CanonicalValue.same(b, a) == derived, s"same is not symmetric: the derived equality says $derived"))
      .and(expect((encoded(a) == encoded(b)) == derived, s"the encodings disagree with the derived equality, which says $derived"))
  }

  test("agrees with the derived equality and the encoding on equal pairs built apart") {
    forall(twins(4, 0.0)) { case (a, b) => agrees(a, b).and(expect(CanonicalValue.same(a, b), "an equal pair built apart is the same")) }
  }

  test("agrees with the derived equality and the encoding on pairs that differ in a few places") {
    forall(twins(4, 0.15)) { case (a, b) => agrees(a, b) }
  }

  test("agrees with the derived equality and the encoding on independent values") {
    forall(Gen.zip(CanonicalGens.value(3), CanonicalGens.value(3))) { case (a, b) => agrees(a, b) }
  }

  test("agrees on pairs that share parts: a value against itself inside containers, and against a changed copy") {
    forall(twins(3, 0.05)) {
      case (a, b) =>
        agrees(arr(a, b), arr(a, a)).and(agrees(obj("x" -> a, "y" -> b), obj("x" -> a, "y" -> a))).and(agrees(arr(a, a), arr(a, a)))
    }
  }

  pureTest("the changed pairs hold both outcomes, so the property above tests differences as well as equality") {
    val sample = Gen.listOfN(2000, twins(4, 0.15)).apply(Gen.Parameters.default, Seed(20261211L)).getOrElse(Nil)
    val equal = sample.count { case (a, b) => a == b }
    val containers = sample.count { case (a, _) => a.depth > 0 }
    expect
      .same(2000, sample.size)
      .and(expect(equal >= 400, s"only $equal of 2000 pairs are equal"))
      .and(expect(equal <= 1600, s"$equal of 2000 pairs are equal"))
      .and(expect(containers >= 400, s"only $containers of 2000 pairs hold a container"))
  }

  /** `[acc, acc]` `n` times from `leaf`: a value of weight about 2^n held in n + 1 nodes. */
  private def doubled(n: Int, leaf: CanonicalValue): CanonicalValue = (1 to n).foldLeft(leaf)((v, _) => arr(v, v))

  /** Equal to [[doubled]] but for its last leaf, `last`: `[doubled(n - 1), near(n - 1)]`. */
  private def near(n: Int, leaf: CanonicalValue, last: CanonicalValue): CanonicalValue =
    (1 to n).foldLeft((leaf, last)) { case ((d, p), _) => (arr(d, d), arr(d, p)) }._2

  pureTest("shared parts: values doubled 16 times and built twice are the same; one differing in its last leaf is not") {
    val x = doubled(16, arr(CInt(1)))
    val y = doubled(16, arr(CInt(1)))
    val z = near(16, arr(CInt(1)), arr(CInt(2)))
    expect
      .same(true, CanonicalValue.same(x, y))
      .and(expect.same(x == y, CanonicalValue.same(x, y)))
      .and(expect.same(false, CanonicalValue.same(x, z)))
      .and(expect.same(x == z, CanonicalValue.same(x, z)))
      .and(expect.same(x.weight, z.weight))
      .and(expect.same(false, CanonicalValue.same(z, x)))
  }

  pureTest("kinds and contents that look alike are told apart exactly as the derived equality tells them") {
    val pairs: List[(CanonicalValue, CanonicalValue, Boolean)] = List(
      (CInt(1), rat(BigInt(1), BigInt(2)), false),
      (rat(BigInt(1), BigInt(3)), rat(BigInt(1), BigInt(3)), true),
      (rat(BigInt(1), BigInt(3)), rat(BigInt(2), BigInt(3)), false),
      (CanonicalGens.int(BigInt(2).pow(4095)), CanonicalGens.int(BigInt(2).pow(4095)), true),
      (CanonicalGens.int(BigInt(2).pow(4095)), CanonicalGens.int(-BigInt(2).pow(4095)), false),
      (t("ab"), CBytes(ByteVector('a'.toByte, 'b'.toByte)), false),
      (CBytes(ByteVector(1, 2)), CBytes(ByteVector(1, 2)), true),
      (CBytes(ByteVector(1, 2)), CBytes(ByteVector(1, 3)), false),
      (True, CBool(true), true),
      (True, False, false),
      (CNull, False, false),
      (CanonicalValue.EmptyArray, CanonicalValue.EmptyMap, false),
      (arr(), CanonicalValue.EmptyArray, true),
      (arr(CNull), arr(), false),
      (arr(CNull, CNull), arr(CInt(0)), false),
      (obj("a" -> CInt(1)), obj("b" -> CInt(1)), false),
      (obj("a" -> CInt(1), "b" -> CInt(2)), obj("b" -> CInt(2), "a" -> CInt(1)), true),
      (obj("a" -> CInt(1), "b" -> CInt(2)), obj("a" -> CInt(2), "b" -> CInt(1)), false),
      (obj("a" -> arr(CInt(1))), arr(t("a"), arr(CInt(1))), false),
      (t("é"), t("é"), false)
    )
    pairs.map {
      case (a, b, same) =>
        expect
          .same(same, CanonicalValue.same(a, b))
          .and(expect.same(same, CanonicalValue.same(b, a)))
          .and(expect.same(same, a == b))
    }
      .reduce(_ and _)
  }

  pureTest("arrays on both sides of the size read by index are the same when built twice, and differ wherever one does") {
    def ints(n: Int, changed: Option[Int]): CanonicalValue =
      arr((0 until n).map(i => CanonicalGens.int(BigInt(if (changed.contains(i)) -i - 1 else i)))*)
    List(0, 1, 31, 32, 33, 64, 1025, 8000).map { n =>
      val positions = List(0, n / 2, n - 1).filter(at => at >= 0 && at < n).distinct
      positions.map { at =>
        expect
          .same(false, CanonicalValue.same(ints(n, None), ints(n, Some(at))))
          .and(expect.same(false, CanonicalValue.same(ints(n, Some(at)), ints(n, None))))
          .and(expect.same(ints(n, None) == ints(n, Some(at)), CanonicalValue.same(ints(n, None), ints(n, Some(at)))))
      }
        .foldLeft(expect.same(true, CanonicalValue.same(ints(n, None), ints(n, None))))(_ and _)
        .and(expect.same(true, CanonicalValue.same(obj("a" -> ints(n, None)), obj("a" -> ints(n, None)))))
    }
      .reduce(_ and _)
  }

  pureTest("a chain as deep as a value may be compares on an ordinary stack") {
    def chain(leaf: CanonicalValue) = (1 to CanonicalValue.MaxDepth).foldLeft(leaf)((v, _) => arr(v))
    expect
      .same(true, CanonicalValue.same(chain(CInt(1)), chain(CInt(1))))
      .and(expect.same(false, CanonicalValue.same(chain(CInt(1)), chain(CInt(2)))))
      .and(expect.same(CanonicalValue.MaxDepth, chain(CInt(1)).depth))
  }
}
