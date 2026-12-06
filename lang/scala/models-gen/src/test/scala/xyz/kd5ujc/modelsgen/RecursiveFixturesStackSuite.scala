package xyz.kd5ujc.modelsgen

import cats.syntax.all._

import xyz.kd5ujc.core.canonical.{CanonicalEntries, Walks}
import xyz.kd5ujc.fixtures.fixture_tree.{Bare, Branch, Mark, Maybe, Node, Tree}
import xyz.kd5ujc.test.fixture
import xyz.kd5ujc.test.stack.StackProbe

import weaver.{Expectations, SimpleIOSuite}

/**
 * The emitter's fixtures that hold themselves (`lang/rust/fixtures/schemas/fixture-tree.cddl`), generated as Scala:
 * a model a caller nests 20,000 deep, through each place a field can hold one (optionally, in an array of arrays, as a
 * map's values, by value, through an alias), is compared, hashed and rendered on half a normal stack, as Rust's
 * generated walks are (conformance.md section 4).
 */
object RecursiveFixturesStackSuite extends SimpleIOSuite {

  private val Deep = 20000

  private def node(label: String): Node = Node(label, BigInt(0), None, Vector(), CanonicalEntries.empty)

  /** `Deep` nodes over `bottom`, each holding the one below it by `link`. */
  private def nodes(bottom: Node)(link: Node => Node): Node = (1 to Deep).foldLeft(bottom)((n, _) => link(n))
  private def trees(bottom: Tree)(link: Tree => Tree): Tree = (1 to Deep).foldLeft(bottom)((t, _) => link(t))

  /**
   * Whether `deep` equals `twin`, built alike, and hashes alike, differs from `other` (equal but at its deepest node),
   * and renders `name` as many times as a rendering shows levels, then `…` for each of the `elided` it cuts at the depth.
   */
  private def walked[A](what: String, deep: A, twin: A, other: A, name: String, elided: Int): Expectations = {
    val rendered = deep.toString
    expect(deep == twin, s"$what: two models built alike are equal")
      .and(expect(deep.hashCode == twin.hashCode, s"$what: and hash alike"))
      .and(expect(deep != other, s"$what: a model whose deepest node differs is another"))
      .and(expect.same(Walks.Depth, rendered.split(java.util.regex.Pattern.quote(s"$name("), -1).length - 1))
      .and(expect.same(elided, rendered.count(_ == '…')))
  }

  test("a record nested 20,000 deep through each place is compared, hashed and rendered") {
    StackProbe.fits("20,000 deep") {
      val links: List[(String, Node => Node)] = List(
        "optionally"            -> (n => node("").copy(next = Some(n))),
        "in an array of arrays" -> (n => node("").copy(rows = Vector(Vector(), Vector(n)))),
        "as a map's values"     -> (n => node("").copy(named = CanonicalEntries.from(List("k" -> Vector(n))).fixture))
      )
      links.foldMap {
        case (what, link) => walked(what, nodes(node(""))(link), nodes(node(""))(link), nodes(node("x"))(link), "Node", 1)
      }
    }(identity)
  }

  test("a choice nested 20,000 deep through each place is compared, hashed and rendered") {
    StackProbe.fits("20,000 deep") {
      // each branch holds the one below it beside an empty tree (both cut at the depth), or beside a text and a record
      val links: List[(String, String, Int, Tree => Tree)] = List(
        ("by value", "Branch", 2, t => Branch(t, Vector(Tree.Empty))),
        ("through an alias", "Branch", 3, t => Branch(Mark.Red, Vector(Bare(BigInt(1)), t))),
        ("optionally", "Maybe", 1, t => Maybe(Some(t), BigInt(2)))
      )
      links.foldMap {
        case (what, name, elided, link) =>
          walked(what, trees(Bare(BigInt(1)))(link), trees(Bare(BigInt(1)))(link), trees(Bare(BigInt(2)))(link), name, elided)
      }
    }(identity)
  }

  pureTest("choices of other alternatives, and a shallow model, compare and render as derived") {
    val tree: Tree = Branch(Maybe(None, BigInt(3)), Vector(Tree.Empty, Mark.Blue, Bare(BigInt(4))))
    expect
      .same("Branch(Maybe(None,3),Vector(Empty, blue, Bare(4)))", tree.toString)
      .and(expect(tree == Branch(Maybe(None, BigInt(3)), Vector(Tree.Empty, Mark.Blue, Bare(BigInt(4)))), "built alike"))
      .and(expect(tree != Branch(Maybe(None, BigInt(3)), Vector(Tree.Empty, Mark.Red, Bare(BigInt(4)))), "another text held"))
      .and(expect(tree != Branch(Maybe(None, BigInt(3)), Vector(Tree.Empty, Mark.Blue)), "fewer held"))
      .and(expect((Maybe(None, BigInt(3)): Tree) != (Bare(BigInt(3)): Tree), "another alternative"))
  }

  pureTest("records that differ in a field or in their shape are unequal") {
    val top = node("a").copy(
      weight = BigInt(1),
      next = Some(node("b")),
      rows = Vector(Vector(node("c"))),
      named = CanonicalEntries.from(List("k" -> Vector(node("d")))).fixture
    )
    val changed: List[(String, Node)] = List(
      "no next"            -> top.copy(next = None),
      "another row"        -> top.copy(rows = top.rows :+ Vector()),
      "a longer row"       -> top.copy(rows = Vector(Vector(node("c"), node("e")))),
      "another key"        -> top.copy(named = CanonicalEntries.from(List("j" -> Vector(node("d")))).fixture),
      "another entry"      -> top.copy(named = top.named.updated("l", Vector())),
      "another weight"     -> top.copy(weight = BigInt(9)),
      "another label held" -> top.copy(next = Some(node("x")))
    )
    expect(top == top.copy(), "a copy is equal").and(changed.foldMap { case (what, other) => expect(top != other, what) })
  }

  pureTest("a model that holds itself round-trips") {
    val tree: Tree = Branch(Maybe(Some(Mark.Blue), BigInt(2)), Vector(Tree.Empty, Bare(BigInt(3))))
    val top = node("a").copy(rows = Vector(Vector(node("c"))), named = CanonicalEntries.from(List("k" -> Vector(node("d")))).fixture)
    expect
      .same(Right(Right(tree)), Tree.codec.encode(tree).map(Tree.codec.decoder.decode))
      .and(expect.same(Right(Right(top)), Node.codec.encode(top).map(Node.codec.decoder.decode)))
  }
}
