package xyz.kd5ujc.benchmarks

import cats.effect.IO
import cats.syntax.all._

import xyz.kd5ujc.core.canonical.{CanonicalError, CanonicalValue}
import xyz.kd5ujc.jlvm.{Compiled, Jlvm, JlvmError, JsonSurface, Parser}

import weaver.SimpleIOSuite

import EqualityCases.{Layout, LevelBuilt}
import GasCases.{GasCase, Work}
import GasRatios.{Shown, Task}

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
      ("==: 64 brooms of 255 arrays over a 65,535-byte text, built twice, compared 64 times", "==", 5248L, 538963200L, Ok),
      ("==: 64 brooms of 240 arrays over one tree of depth 15 per side, built twice", "==", 82L, 8419252L, Ok),
      ("==: 16 brooms of 240 arrays over their own trees of depth 15 from the data, built twice", "==", 82L, 2104852L, Ok),
      ("==: a spine of 250 arrays a list also holds, node by node, compared 4096 times", "==", 131072L, 4317184L, Ok),
      (
        "==: binary trees of depth 17 built a level at a time, children taken in a shuffled order, compared 64 times",
        "==",
        5248L,
        33557632L,
        Ok
      ),
      ("==: binary trees of depth 17 built a level at a time, children taken in order, compared 64 times", "==", 5248L, 33557632L, Ok),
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
      ("unique: data [x, y], 256 4096-bit integers each", "unique", 0L, 68048L, Ok),
      (
        "==: binary trees of depth 14 built a level at a time, children taken in a shuffled order, compared 64 times",
        "==",
        5248L,
        4197504L,
        Ok
      ),
      (
        "==: binary trees of depth 14 built a level at a time, children taken in order, compared 64 times",
        "==",
        5248L,
        4197504L,
        Ok
      ),
      (
        "==: binary trees of depth 15 built a level at a time, children taken in a shuffled order, compared 64 times",
        "==",
        5248L,
        8391808L,
        Ok
      ),
      (
        "==: binary trees of depth 15 built a level at a time, children taken in order, compared 64 times",
        "==",
        5248L,
        8391808L,
        Ok
      ),
      (
        "==: binary trees of depth 16 built a level at a time, children taken in a shuffled order, compared 64 times",
        "==",
        5248L,
        16780416L,
        Ok
      ),
      (
        "==: binary trees of depth 16 built a level at a time, children taken in order, compared 64 times",
        "==",
        5248L,
        16780416L,
        Ok
      ),
      (
        "in: binary tree of depth 14 built a level at a time, children taken in a shuffled order, against 1 copy differing in the last leaf, 64 times",
        "in",
        5248L,
        4198976L,
        Ok
      ),
      (
        "in: binary tree of depth 14 built a level at a time, children taken in order, against 1 copy differing in the last leaf, 64 times",
        "in",
        5248L,
        4198976L,
        Ok
      ),
      (
        "in: binary tree of depth 14 built a level at a time, children taken in a shuffled order, against 4 copies differing in the last leaf, 64 times",
        "in",
        5248L,
        10490624L,
        Ok
      ),
      (
        "in: binary tree of depth 14 built a level at a time, children taken in order, against 4 copies differing in the last leaf, 64 times",
        "in",
        5248L,
        10490624L,
        Ok
      ),
      (
        "in: binary tree of depth 14 built a level at a time, children taken in a shuffled order, against 16 copies differing in the last leaf, 64 times",
        "in",
        5248L,
        35657216L,
        Ok
      ),
      (
        "in: binary tree of depth 14 built a level at a time, children taken in order, against 16 copies differing in the last leaf, 64 times",
        "in",
        5248L,
        35657216L,
        Ok
      ),
      (
        "unique: [x, y], binary trees of depth 16 built a level at a time, children taken in a shuffled order, 64 times",
        "unique",
        2944L,
        33649408L,
        Ok
      ),
      (
        "unique: [x, y], binary trees of depth 16 built a level at a time, children taken in order, 64 times",
        "unique",
        2944L,
        33649408L,
        Ok
      ),
      (
        "intersect: [x] in [y], binary trees of depth 16 built a level at a time, children taken in a shuffled order, 64 times",
        "intersect",
        5248L,
        33617024L,
        Ok
      ),
      (
        "intersect: [x] in [y], binary trees of depth 16 built a level at a time, children taken in order, 64 times",
        "intersect",
        5248L,
        33617024L,
        Ok
      )
    )
  }

  test("each equality, membership and deduplication case: exactly these, in order, each charged and checked exactly") {
    Jlvm.load[IO].flatMap { jlvm =>
      EqualityCases.all
        .traverse(GasRatios.prepare(jlvm))
        .leftMap(GasRatios.Failure(_))
        .liftTo[IO]
        .flatMap { prepared =>
          // every baseline evaluates to a value: a failed one's gas and time would be a partial evaluation's
          val baselines = prepared.map { p =>
            p.c.name -> (p.baseline match {
              case Task.Evaluation(b, data) => Some(Shown.of(jlvm.evaluate(b, data, Map.empty, GasRatios.unlimited).result))
              case _                        => None
            })
          }
          prepared
            .traverse(p => GasRatios.checked(jlvm, p).map(shown => p.charged(jlvm).map((p.c.name, p.c.group, p.c.adjust, _, shown))))
            .map(rows => (baselines, rows.sequence))
        }
        .map { (baselines, got) =>
          expect
            .same(67, EqualityCases.all.size)
            .and(expect.same(EqualityCases.all.map(_.name -> Some(Shown.Ok)), baselines))
            .and(expect.same(Right(expected), got))
            // each an evaluation of the operation it names, over plain data: no deduplication recipe
            .and(expect.same(List.fill(67)(Work.Evaluate), EqualityCases.all.map(_.work)))
            .and(expect.same(Nil, EqualityCases.all.filter(c => DedupInputs.isRecipe(c.data)).map(_.name)))
        }
    }
  }

  test("each level-built case: its trees the data's, wrapped once, its near-copies differing in the last leaf alone, its values exact") {
    type Outcome = Either[JlvmError | CanonicalError, CanonicalValue]
    // per case: the tree each lowest level of its data builds, and its program's value; or the data's refusal
    type Evaluated = Option[Either[JlvmError, (List[(String, Outcome)], Outcome)]]
    // `[tree]`'s value, as the data's parser gives it: what reduce's last level holds
    def wrapped(tree: String): Outcome = JsonSurface.parse(s"[$tree]")
    def array(n:      Int, v: Outcome): Outcome = v.flatMap(x => CanonicalValue.array(Vector.fill(n)(x)))
    val (yes, no) = (Right(CanonicalValue.CBool(true)), Right(CanonicalValue.CBool(false)))
    val (equal, near) = (EqualityCases.tree(_: Int), EqualityCases.nearTree(_: Int, "2"))
    // each case: the tree each lowest level of its data builds, and the value each of its 64 evaluations gives
    def cases(how: Layout): List[(String, LevelBuilt, List[(String, String)], Outcome)] = {
      def built(d: Int, what: String = "binary trees") = s"$what of depth $d built a level at a time, children taken ${how.how}"
      def pair(d:  Int) = List("lx" -> equal(d), "ly" -> equal(d))
      List(14, 15, 16, 17).map(d => (s"==: ${built(d)}, compared 64 times", LevelBuilt(d, how), pair(d), yes)) ++
      List(1 -> "1 copy", 4 -> "4 copies", 16 -> "16 copies").map {
        case (k, copies) =>
          (
            s"in: ${built(14, "binary tree")}, against $copies differing in the last leaf, 64 times",
            LevelBuilt(14, how),
            ("lx" -> equal(14)) :: (1 to k).toList.map(i => s"lc$i" -> near(14)),
            no
          )
      } ++ List(
        (s"unique: [x, y], ${built(16)}, 64 times", LevelBuilt(16, how), pair(16), array(1, wrapped(equal(16)))),
        (s"intersect: [x] in [y], ${built(16)}, 64 times", LevelBuilt(16, how), pair(16), yes)
      )
    }
    val byName = EqualityCases.all.map(c => c.name -> c).toMap
    Jlvm.load[IO].map { jlvm =>
      def run(program: String, data: CanonicalValue): Outcome =
        Parser.parse(program).flatMap(Compiled(_)).flatMap(p => jlvm.evaluate(p, data, Map.empty, GasRatios.unlimited).result)
      val all = Layout.values.toList.flatMap(cases)
      val got: List[(String, Evaluated)] = all.map {
        case (name, tree, lowest, _) =>
          name -> byName.get(name).map { c =>
            JsonSurface
              .parse(c.data)
              .map(data => (lowest.map((from, _) => from -> run(tree.build(from).noSpaces, data)), run(c.program, data)))
          }
      }
      val wanted: List[(String, Evaluated)] = all.map {
        case (name, _, lowest, each) => name -> Some(Right((lowest.map((from, t) => from -> wrapped(t)), array(64, each))))
      }
      expect
        .same(18, all.size)
        .and(expect.same(wanted, got))
        // the last leaf a walk meets: the lowest level's last in order, elsewhere when shuffled
        .and(expect.same(List(8191, 16383, 32767, 65535), List(14, 15, 16, 17).map(LevelBuilt(_, Layout.InOrder).last)))
        .and(expect.same(Nil, List(14, 15, 16, 17).filter(d => LevelBuilt(d, Layout.Shuffled).last == (1 << (d - 1)) - 1)))
    }
  }

  pureTest("each walk-order case's own levels: each a permutation of the level below, siblings side by side only in order") {
    val (shuffled, inOrder) = (
      "==: binary trees of depth 17 built a level at a time, children taken in a shuffled order, compared 64 times",
      "==: binary trees of depth 17 built a level at a time, children taken in order, compared 64 times"
    )
    val prefix = "$accumulator."
    // each level's children, from 2^16 down to 2, as indices into the level below: the paths its parents hold
    def levels(c: GasCase): Option[List[Vector[Int]]] =
      JsonSurface
        .parse(c.data)
        .toOption
        .flatMap {
          case m: CanonicalValue.CMap => m.entries.get("levels")
          case _                      => None
        }
        .flatMap {
          case CanonicalValue.CArray(ls) =>
            ls.toList.traverse {
              case CanonicalValue.CArray(parents) =>
                parents.flatTraverse {
                  case CanonicalValue.CArray(children) =>
                    children.traverse {
                      case CanonicalValue.CText(path) if path.startsWith(prefix) => path.drop(prefix.length).toIntOption
                      case _                                                     => None
                    }
                  case _ => None
                }
              case _ => None
            }
          case _ => None
        }
    val byName = EqualityCases.all.map(c => c.name -> c).toMap
    val (s, o) = (byName.get(shuffled).flatMap(levels), byName.get(inOrder).flatMap(levels))
    val sizes = (16 to 1 by -1).toList.map(1 << _)
    // how many of a level's sibling pairs are adjacent in the level below
    def adjacent(children: Vector[Int]) = (0 until children.size / 2).count(p => (children(2 * p) - children(2 * p + 1)).abs == 1)
    expect
      .same(Some(sizes.map(Vector.range(0, _))), s.map(_.map(_.sorted)))
      .and(expect.same(Some(sizes.map(Vector.range(0, _))), o))
      .and(expect.same(Some(List(2, 2, 2, 0, 1, 1, 1, 0, 1, 1, 1, 2, 1, 2, 0, 1)), s.map(_.map(adjacent))))
      .and(expect.same(Some(18), s.map(_.map(adjacent).sum)))
      .and(expect.same(Some(65535), o.map(_.map(adjacent).sum)))
  }
}
