package xyz.kd5ujc.jlvm

import cats.syntax.all._

import scala.collection.immutable.TreeSet

import xyz.kd5ujc.core.canonical.CanonicalValue.{CArray, CText, MapShape}
import xyz.kd5ujc.core.canonical.{CanonicalError, CanonicalValue, Preview, ValueKind}
import xyz.kd5ujc.jlvm.JlvmError._

/**
 * The checked form of a program. Every special form's shape (`if`, `let`, the callbacks) is validated once, by
 * [[Node.compile]], so evaluation never meets a malformed form; what remains are value errors.
 */
enum Node {
  case Const(value: CanonicalValue)

  /** A path the program writes, its segments counted once, at compilation: an evaluation counts none of them. */
  case Read(path: CountedPath, default: Option[CanonicalValue])

  /** `var` with a computed path: text is parsed as a data path; an array gives the exact segments of a data path. */
  case ReadAt(path: Node, default: Option[CanonicalValue])
  case ArrayOf(items: Vector[Node])

  /**
   * Keys are checked text, distinct and ordered once, at compilation: evaluation never rescans or compares them. The
   * values are evaluated in the order of `shape.keys`, code-point order.
   */
  case ObjectOf(shape: MapShape, values: Vector[Node])

  /** An operation on evaluated arguments ([[PureOps]]). */
  case Strict(op: Op, args: Vector[Node])

  /** A [[Ops.Variadic]] strict operation on the elements of one array value. */
  case Spread(op: Op, arg: Node)

  /** `if`: the first branch whose condition is truthy, else `otherwise` (null when the program gives no else). */
  case Cond(branches: Vector[(Node, Node)], otherwise: Node)

  /** `and`, `or`, `default`: arguments evaluated left to right, only as far as needed. */
  case Logic(kind: Node.Logical, args: Vector[Node])

  /** `let`: each binding sees the ones before it; the body sees all of them, as `$name`. */
  case Bind(bindings: Vector[(String, Node)], body: Node)

  /** `map`, `filter`, `all`, `none`, `find`, `count`: the body runs per element with `$current` and `$index`. */
  case Each(kind: Node.Iteration, over: Node, body: Node)

  /** `some`, with an optional quorum (metakit): at least `min` elements satisfy the body; `min` defaults to 1. */
  case Quorum(over: Node, body: Node, min: Option[Node])

  /**
   * `reduce`: the body runs per element with `$current`, `$accumulator` and `$index`. Without `init`, the first element
   * is the initial accumulator and the body runs from the second; an empty array gives null.
   */
  case Fold(over: Node, body: Node, init: Option[Node])

  /** `missing`, `missing_some`: which data paths are absent. */
  case Lookup(op: Op, args: Vector[Node])

  /** Cryptographic operations. */
  case Crypto(op: Op, args: Vector[Node])
}

/** A name a callback binds in its body, read as `$` and the name (docs/specs/jlvm.md §4.3). */
enum CallbackName(val text: String) {
  case Current extends CallbackName("current")
  case Index extends CallbackName("index")
  case Accumulator extends CallbackName("accumulator")
}

object CallbackName {

  /** What every callback binds. */
  val OfElement: Vector[CallbackName] = Vector(Current, Index)

  /** What `reduce`'s binds. */
  val OfFold: Vector[CallbackName] = OfElement :+ Accumulator
}

object Node {

  enum Logical(val op: Op) {
    case And extends Logical(Op.And)
    case Or extends Logical(Op.Or)
    case Default extends Logical(Op.Default)
  }

  enum Iteration(val op: Op) {
    case Map extends Iteration(Op.Map)
    case Filter extends Iteration(Op.Filter)
    case All extends Iteration(Op.All)
    case None extends Iteration(Op.None)
    case Find extends Iteration(Op.Find)
    case Count extends Iteration(Op.Count)
  }

  /** Names a `let` may bind: non-empty, without `.` (the path separator) or a leading `$` (the reference sigil). */
  def bindable(name: String): Boolean = name.nonEmpty && !name.contains('.') && !name.startsWith("$")

  /**
   * Program depth and size are bounded ([[Program.MaxDepth]], [[Program.MaxSize]]), so this recursion is bounded too, and
   * its work is linear in the program's size, besides ordering each map expression's n keys and each `let`'s names:
   * O(n log n) comparisons, once here, so that an evaluation compares none of a map expression's keys.
   */
  private[jlvm] def compile(program: Program, kernels: Kernels): Either[JlvmError, Node] =
    node(program.expr, TreeSet.empty(using kernels.names))(using kernels)

  private def malformed[A](reason: MalformedReason): Either[JlvmError, A] = JlvmError.Malformed(reason).asLeft

  /**
   * `bound` holds the names in scope that the program binds: `let`'s, and in a callback's body the callback's
   * ([[CallbackName]]). A plain path whose first segment is one of them is rejected: a binding is read
   * only as `$name`, so a plain path never reads the data where the binding was meant. Names are chosen by the program,
   * so they are kept in a sorted set, in [[Kernels.names]] order, never hashed.
   */
  private def node(e: Expr, bound: TreeSet[String])(using kernels: Kernels): Either[JlvmError, Node] = {
    kernels.steps.step()
    e match {
      case Expr.Lit(v) => Const(v).asRight
      case Expr.Var(ref @ VarRef.Data(path), _) if path.headOption.exists(bound.contains) =>
        val n = Preview.of(path.headOption.getOrElse(""))
        malformed(
          MalformedReason.BindingShadow(Preview.of(ref.render), n)
        )
      case Expr.Var(ref, d) => Read(CountedPath(ref), d).asRight
      case Expr.VarAt(p, d) => node(p, bound).map(ReadAt(_, d))
      case Expr.Spread(op, a) =>
        def notArray(kind: ValueKind) = malformed[Node](MalformedReason.SpreadKind(op, kind))
        node(a, bound).flatMap {
          case n @ Const(CArray(_)) => Spread(op, n).asRight
          case Const(v)             => notArray(ValueKind.of(v))
          case ObjectOf(_, _)       => notArray(ValueKind.Map)
          case n                    => Spread(op, n).asRight
        }
      case Expr.Arr(items) => items.traverse(node(_, bound)).map(ArrayOf(_))
      case Expr.Obj(fields) =>
        def objectKey(e: CanonicalError) = JlvmError.Malformed(MalformedReason.ObjectKey(e))
        fields.toVector.traverse { case (k, x) => (CanonicalValue.text(k).leftMap(objectKey), node(x, bound)).tupled }.flatMap { fs =>
          val sorted = fs.sortBy(_._1.value)(using kernels.keys)
          CanonicalValue.mapShape(sorted.map(_._1)).bimap(objectKey, ObjectOf(_, sorted.map(_._2)))
        }
      case Expr.Apply(op, args) => apply(op, args, bound)
    }
  }

  /** Fields in [[Kernels.keys]] order (code points). */
  private def sorted[A](fields: Vector[(String, A)])(using kernels: Kernels): Vector[(String, A)] =
    fields.sortBy(_._1)(using kernels.keys)

  private def apply(op: Op, args: Vector[Expr], bound: TreeSet[String])(using kernels: Kernels): Either[JlvmError, Node] = {
    def node(e: Expr): Either[JlvmError, Node] = Node.node(e, bound)
    // a callback's body alone sees its names: the collection, `some`'s minimum and `reduce`'s initial value are outside it
    def body(e: Expr, callback: Vector[CallbackName]): Either[JlvmError, Node] = Node.node(e, bound ++ callback.map(_.text))
    def each(kind: Iteration) = args match {
      case Vector(over, b) => (node(over), body(b, CallbackName.OfElement)).mapN(Each(kind, _, _))
      case _               => malformed(MalformedReason.FormArguments(op, ArgumentCount.Exactly(2), args.size))
    }
    def nodes = args.traverse(node)
    op match {
      case Op.If =>
        def branches(ns: Vector[Node]) = ns.grouped(2).collect { case Vector(c, t) => (c, t) }.toVector
        nodes.flatMap {
          case ns if ns.size >= 2 && ns.size % 2 == 0 => Cond(branches(ns), Const(CanonicalValue.CNull)).asRight
          case pairs :+ otherwise if pairs.size >= 2 => Cond(branches(pairs), otherwise).asRight
          case _                                     => malformed(MalformedReason.FormArguments(op, ArgumentCount.AtLeast(2), args.size))
        }
      case Op.And                     => nodes.map(Logic(Logical.And, _))
      case Op.Or                      => nodes.map(Logic(Logical.Or, _))
      case Op.Default                 => nodes.map(Logic(Logical.Default, _))
      case Op.Let                     => let(args, bound)
      case Op.Map                     => each(Iteration.Map)
      case Op.Filter                  => each(Iteration.Filter)
      case Op.All                     => each(Iteration.All)
      case Op.None                    => each(Iteration.None)
      case Op.Find                    => each(Iteration.Find)
      case Op.Count if args.size == 2 => each(Iteration.Count)
      case Op.Some =>
        args match {
          case Vector(over, b) => (node(over), body(b, CallbackName.OfElement)).mapN(Quorum(_, _, scala.None))
          case Vector(over, b, min) =>
            (node(over), body(b, CallbackName.OfElement), node(min)).mapN((o, c, m) => Quorum(o, c, scala.Some(m)))
          case _ => malformed(MalformedReason.FormArguments(op, ArgumentCount.Between(2, 3), args.size))
        }
      case Op.Reduce =>
        args match {
          case Vector(over, b) => (node(over), body(b, CallbackName.OfFold)).mapN(Fold(_, _, scala.None))
          case Vector(over, b, init) =>
            (node(over), body(b, CallbackName.OfFold), node(init)).mapN((o, c, i) => Fold(o, c, scala.Some(i)))
          case _ => malformed(MalformedReason.FormArguments(op, ArgumentCount.Between(2, 3), args.size))
        }
      case Op.Missing | Op.MissingSome                       => nodes.map(Lookup(op, _))
      case _ if PureOps(op, Vector.empty, kernels).isDefined => nodes.map(Strict(op, _))
      case _                                                 => nodes.map(Crypto(op, _))
    }
  }

  /**
   * `[[[name, expr], ...], body]`, or `[{name: expr, ...}, body]` with bindings in code-point order of the names. The
   * arguments' shape is checked first, then each binding in order, its shape and then its name (jlvm.md section 4.2).
   */
  private def let(args: Vector[Expr], bound: TreeSet[String])(using kernels: Kernels): Either[JlvmError, Node] = {
    def name(n: String): Either[JlvmError, String] =
      Either.cond(
        bindable(n),
        n,
        JlvmError.Malformed(MalformedReason.BindingName(Preview.of(n)))
      )
    def bindings(first: Expr): Either[JlvmError, Vector[(String, Expr)]] = first match {
      case Expr.Arr(pairs) =>
        pairs.traverse {
          case Expr.Arr(Vector(Expr.Lit(CText(n)), x)) => name(n).map(_ -> x)
          case _                                       => malformed(MalformedReason.BindingShape)
        }
      case Expr.Obj(fields) => sorted(fields.toVector).traverse { case (n, x) => name(n).map(_ -> x) }
      case _                => malformed(MalformedReason.BindingsShape)
    }
    args match {
      case Vector(first, body) =>
        bindings(first).flatMap { bs =>
          val names = bs.map(_._1).sorted(using kernels.names)
          Either.cond(
            names.zip(names.drop(1)).forall((a, b) => !kernels.names.equiv(a, b)),
            bs,
            JlvmError.Malformed(MalformedReason.DuplicateBinding)
          )
        }.flatMap { bs =>
          // each binding sees the ones before it, and the body sees all of them: one pass, carrying the scope forward
          bs.foldLeftM((Vector.empty[(String, Node)], bound)) {
            case ((done, scope), (n, x)) => node(x, scope).map(c => (done :+ (n -> c), scope + n))
          }.flatMap { case (compiled, scope) => node(body, scope).map(Bind(compiled, _)) }
        }
      case _ => malformed(MalformedReason.BindingsShape)
    }
  }
}
