package xyz.kd5ujc.benchmarks

import cats.effect.IO
import cats.syntax.all._

import xyz.kd5ujc.jlvm.Jlvm

import weaver.SimpleIOSuite

import GasCases.Work
import GasRatios.Shown

object EqualityCasesSuite extends SimpleIOSuite {

  /**
   * Each case's name, group, adjustment, charge and outcome, as `check` prints them (and `gas_ratios.rs` alike): the
   * near-copies' comparisons are false by design, as `tools/gas/shape.py`'s suites expect.
   */
  private val expected: List[(String, String, Long, Long, Shown)] = {
    import Shown.{False, Ok}
    List(
      ("==: [acc, acc] x12 from [1], built twice", "==", 32L, 24624L, Ok),
      ("==: [acc, acc] x20 from [1], built twice", "==", 32L, 6291504L, Ok),
      ("==: [acc, acc] x21 from [1], built twice", "==", 32L, 12582960L, Ok),
      ("!=: [acc, acc] x20 from [1], built twice", "!=", 32L, 6291504L, False),
      ("===: [acc, acc] x20 from [1], built twice", "===", 32L, 6291504L, Ok),
      ("==: [acc, acc] x20 against one differing in the last leaf", "==", 32L, 6291504L, False),
      ("==: [acc x16] x5 from [1], built twice", "==", 32L, 4334164L, Ok),
      ("==: [acc, acc] x20 from [[]], built twice", "==", 32L, 6291504L, Ok),
      ("==: [acc, acc] x20 from a literal one-text array, built twice", "==", 32L, 8388656L, Ok),
      ("==: {a: acc, b: acc} x19 from [1], built twice", "==", 32L, 7340072L, Ok),
      ("==: data binary trees of depth 17, unshared", "==", 32L, 524336L, Ok),
      ("==: data maps of 16,384 short keys, unshared", "==", 32L, 155956L, Ok),
      ("==: data map trees of depth 15, unshared", "==", 32L, 393256L, Ok),
      ("==: data [a0] and [a1], binary trees of depth 17 the data still holds", "==", 32L, 524338L, Ok),
      ("==: data map trees of depth 15, each given a new key while the data holds it", "==", 32L, 393262L, Ok),
      ("==: 64 brooms of 255 arrays over a 65,535-byte text, built twice", "==", 32L, 8421300L, Ok),
      ("==: 64 brooms of 240 arrays over one tree of depth 15 per side, built twice", "==", 32L, 8419252L, Ok),
      ("==: 16 brooms of 240 arrays over their own trees of depth 15 from the data, built twice", "==", 32L, 2104852L, Ok),
      ("==: a spine of 250 arrays a list also holds, node by node, compared 64 times", "==", 2048L, 67456L, Ok),
      (
        "==: binary trees of depth 17 built a level at a time, children taken in a shuffled order, compared 64 times",
        "==",
        2048L,
        33563968L,
        Ok
      ),
      ("==: binary trees of depth 17 built a level at a time, children taken in order, compared 64 times", "==", 2048L, 33563968L, Ok),
      ("in: [acc, acc] x12 in [it, built again]", "in", 32L, 24648L, Ok),
      ("in: [acc, acc] x20 in [it, built again]", "in", 32L, 6291528L, Ok),
      ("in: [acc, acc] x21 in [it, built again]", "in", 32L, 12582984L, Ok),
      ("in: [acc, acc] x19 against 8 copies differing in the last leaf", "in", 32L, 14155848L, False),
      ("in: [acc, acc] x18 against 1 copy differing in the last leaf", "in", 32L, 1572936L, False),
      ("in: [acc, acc] x18 against 2 copies differing in the last leaf", "in", 32L, 2359368L, False),
      ("in: [acc, acc] x18 against 4 copies differing in the last leaf", "in", 32L, 3932232L, False),
      ("in: [acc, acc] x18 against 8 copies differing in the last leaf", "in", 32L, 7077960L, False),
      ("in: [acc, acc] x18 against 16 copies differing in the last leaf", "in", 32L, 13369416L, False),
      ("in: data tree of depth 14 against 1 unshared copy differing in the last leaf", "in", 32L, 65608L, False),
      ("in: data tree of depth 14 against 2 unshared copies differing in the last leaf", "in", 32L, 98376L, False),
      ("in: data tree of depth 14 against 4 unshared copies differing in the last leaf", "in", 32L, 163912L, False),
      ("in: data tree of depth 14 against 8 unshared copies differing in the last leaf", "in", 32L, 294984L, False),
      ("in: data tree of depth 14 against 16 unshared copies differing in the last leaf", "in", 32L, 557128L, False),
      ("unique: [x, y], [acc, acc] x18, built twice", "unique", 21L, 3147208L, Ok),
      ("intersect: [x] in [y], [acc, acc] x18, built twice", "intersect", 32L, 3146702L, Ok),
      ("unique: data [x, y], binary trees of depth 16, unshared", "unique", 0L, 525768L, Ok),
      ("intersect: data [x] in [y], binary trees of depth 16, unshared", "intersect", 32L, 525262L, Ok),
      ("unique: [x, y], {a: acc, b: acc} x17, built twice", "unique", 21L, 3671480L, Ok),
      ("unique: data [x, y], map trees of depth 14, unshared", "unique", 0L, 394680L, Ok),
      ("unique: [x, y], [acc x16] x5, built twice", "unique", 21L, 8669712L, Ok),
      ("unique: [x, y], [acc, acc] x18 from [[]], built twice", "unique", 21L, 3147208L, Ok),
      ("unique: [x, y], [acc, acc] x17 from a one-text array, built twice", "unique", 21L, 2098632L, Ok),
      ("unique: x16 and 8 copies differing in the last leaf", "unique", 21L, 3545387L, Ok),
      ("intersect: [x16] in 8 copies differing in the last leaf", "intersect", 32L, 3543138L, False),
      ("unique: data tree d13 and 8 unshared copies differing in the last leaf", "unique", 0L, 301355L, Ok),
      ("unique: data [x, y], maps of 16,384 keys of 1-3 characters, unshared", "unique", 0L, 313296L, Ok),
      ("unique: data [x, y], map trees {aa, b} of depth 14, unshared", "unique", 0L, 460212L, Ok),
      ("unique: [x, y], {aa: acc, b: acc} x17, built twice", "unique", 21L, 4195764L, Ok),
      ("unique: data [x, y], 256 4096-bit integers each", "unique", 0L, 68048L, Ok)
    )
  }

  test("each equality, membership and deduplication case: exactly these, in order, each charged and checked exactly") {
    Jlvm.load[IO].flatMap { jlvm =>
      EqualityCases.all.traverse { c =>
        GasRatios
          .prepare(jlvm)(c)
          .flatMap(p => p.charged(jlvm).map(p -> _))
          .leftMap(GasRatios.Failure(_))
          .liftTo[IO]
          .flatMap { case (p, charge) => GasRatios.checked(jlvm, p).map((c.name, c.group, c.adjust, charge, _)) }
      }.map { got =>
        expect
          .same(51, EqualityCases.all.size)
          .and(expect.same(expected, got))
          // each an evaluation of the operation it names, over plain data: no deduplication recipe
          .and(expect.same(List.fill(51)(Work.Evaluate), EqualityCases.all.map(_.work)))
          .and(expect.same(Nil, EqualityCases.all.filter(c => DedupInputs.isRecipe(c.data)).map(_.name)))
      }
    }
  }

  pureTest("a shuffled level is a permutation of the level below, whose sibling pairs almost never lie side by side") {
    // each level's children, 2 to 2^16 of them, in the walk-order case's seeds: how many of its sibling pairs are
    // adjacent in the level below, against all of them in order
    val sizes = (1 to 16).toList.map(1 << _)
    def adjacent(order: Vector[Int]) = (0 until order.size / 2).count(p => (order(2 * p) - order(2 * p + 1)).abs == 1)
    val orders = sizes.map(n => EqualityCases.shuffled(n, 0x2545f4914f6cdd1dL + n))
    expect
      .same(sizes.map(Vector.range(0, _)), orders.map(_.sorted))
      .and(expect.same(List(1, 0, 2, 1, 2, 1, 1, 1, 0, 1, 1, 1, 0, 2, 2, 2), orders.map(adjacent)))
      .and(expect.same(sizes.map(_ / 2), sizes.map(n => adjacent(Vector.range(0, n)))))
  }
}
