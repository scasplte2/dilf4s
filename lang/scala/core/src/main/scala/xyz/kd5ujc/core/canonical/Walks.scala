package xyz.kd5ujc.core.canonical

import cats.Eval

import scala.annotation.tailrec
import scala.util.hashing.MurmurHash3

/**
 * The walks of a generated model that holds itself, such as a JLVM expression (conformance.md section 4): models-gen
 * gives its case classes an equality and a hash that keep stacks of their own, and a rendering that recurses no deeper
 * than [[Depth]] levels, so a model a caller nests as deep as it likes is compared, hashed and rendered without a frame
 * per level. The generated code says, for the rule every record of the cycle holds (its pivot), what each node holds
 * and how it is hashed and rendered from what it holds; these run it.
 *
 * Each agrees with what Scala derives for a case class wherever that finishes: the equality is the derived one, the
 * hash is the derived hash, and the rendering is the derived one to [[Depth]] levels of the pivot, each deeper one
 * shown as `…`, as Rust's generated `Debug` and [[CanonicalValue.inspect]] show them.
 */
object Walks {

  /** How many levels of a model a rendering shows: [[CanonicalValue.DebugDepth]], as the SDKs' `DEBUG_DEPTH`. */
  val Depth: Int = CanonicalValue.DebugDepth

  /** What a rendering shows for a level past [[Depth]]. */
  val Elided: String = "…"

  /**
   * Whether `a` and `b` are the same model, from a worklist of pairs of nodes: `matched` checks two nodes' own fields
   * and shape, cheap first, and gives the pairs of nodes they hold when they agree but for those, none when they differ.
   * A pair of one node twice is the same without a look inside it.
   */
  def same[A <: AnyRef](a: A, b: A)(matched: (A, A) => Option[Iterator[(A, A)]]): Boolean = {
    @tailrec
    def go(todo: List[(A, A)]): Boolean =
      todo match {
        case Nil                      => true
        case (x, y) :: rest if x eq y => go(rest)
        case (x, y) :: rest =>
          matched(x, y) match {
            case Some(held) => go(held.toList ::: rest)
            case None       => false
          }
      }
    go(List(a -> b))
  }

  /** A hash still to compute, or a field of hashes: a step of the walk's own stack. */
  type Step[A] = Eval[A]

  /** `a`, computed. */
  def now[A](a: A): Step[A] = Eval.now(a)

  /** `step`, built only when the walk reaches it. */
  def defer[A](step: => Step[A]): Step[A] = Eval.defer(step)

  /** Each of `xs` through `f`, in order, as the walk reaches it. */
  def each[A, B](xs: Vector[A])(f: A => Step[B]): Step[Vector[B]] =
    xs.foldLeft(now(Vector.empty[B]))((done, x) => done.flatMap(bs => f(x).map(bs :+ _)))

  /** `x`'s value through `f`, if present, as the walk reaches it. */
  def option[A, B](x: Option[A])(f: A => Step[B]): Step[Option[B]] = x.fold(now(Option.empty[B]))(a => defer(f(a)).map(Some(_)))

  /** Each of `m`'s values through `f`, in `m`'s order, under its key. */
  def entries[A, B](m: CanonicalEntries[A])(f: A => Step[B]): Step[CanonicalEntries[B]] =
    each(m.toVector)((k, v) => f(v).map(k -> _)).map(CanonicalEntries.insertedLike(m, _))

  /** Each of `m`'s values through `f`, under its key, in `m`'s order. */
  def mapped[A, B](m: CanonicalEntries[A])(f: A => B): CanonicalEntries[B] =
    CanonicalEntries.insertedLike(m, m.iterator.map((k, v) => k -> f(v)))

  /**
   * The hash Scala derives for a case class named `prefix` whose fields hash as `fields` do: a node the model holds is
   * given as its hash, an array of them as the array of their hashes, so each mixes in as the node itself would.
   */
  def productHash(prefix: String, fields: Any*): Int =
    if (fields.isEmpty) prefix.hashCode
    else
      MurmurHash3.finalizeHash(
        fields.foldLeft(MurmurHash3.mix(MurmurHash3.productSeed, prefix.hashCode))((h, f) => MurmurHash3.mix(h, f.##)),
        fields.size
      )

  /**
   * The rendering Scala derives for a case class named `prefix` whose fields render as `fields` do: a node the model
   * holds is given as its rendering, an array of them as the array of their renderings.
   */
  def rendered(prefix: String, fields: Any*): String = fields.mkString(s"$prefix(", ",", ")")
}
