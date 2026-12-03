package xyz.kd5ujc.benchmarks

import cats.syntax.all._

import xyz.kd5ujc.core.canonical.CanonicalValue._
import xyz.kd5ujc.core.canonical.{CanonicalError, CanonicalValue, Preview}
import xyz.kd5ujc.jlvm.{JlvmError, JsonSurface}

/** Compact host-input recipes keep parsing and duplicate copies out of the largest deduplication benchmarks. */
object DedupInputs {
  enum Kind { case Integer, ShortText, CommonPrefix }
  enum Order { case Ascending, Descending, Permuted, Repeated }
  enum Error {
    case RecipeFields(count: Int)
    case Count(value: Preview)
    case InputKind(value: Preview)
    case InputOrder(value: Preview)
    case NonBijective(count: Int)
    case Canonical(cause: CanonicalError)
    case Surface(cause: JlvmError)
  }

  private def kind(s: String): Either[Error, Kind] = s match {
    case "int"    => Kind.Integer.asRight
    case "short"  => Kind.ShortText.asRight
    case "prefix" => Kind.CommonPrefix.asRight
    case other    => Error.InputKind(Preview.of(other)).asLeft
  }

  private def order(s: String): Either[Error, Order] = s match {
    case "ascending"  => Order.Ascending.asRight
    case "descending" => Order.Descending.asRight
    case "permuted"   => Order.Permuted.asRight
    case "repeated"   => Order.Repeated.asRight
    case other        => Error.InputOrder(Preview.of(other)).asLeft
  }

  private def index(i: Int, n: Int, order: Order): Int = order match {
    case Order.Ascending  => i
    case Order.Descending => n - 1 - i
    case Order.Repeated   => i                     % 32
    case Order.Permuted   => ((i.toLong * 104729L) % n).toInt
  }

  private def textValues(n: Int, o: Order, prefix: String): Either[Error, Vector[CanonicalValue]] =
    Vector.tabulate(n)(i => CanonicalValue.text(prefix + f"${index(i, n, o)}%08d")).sequence.leftMap(Error.Canonical(_))

  /** What starts a deduplication recipe; any other text is JSON surface data (`dedup_input` in `gas_ratios.rs`). */
  val RecipePrefix: String = "dedup:"

  /** Whether `text` is a recipe, read or refused as one, decided from its prefix alone before anything is built. */
  def isRecipe(text: String): Boolean = text.startsWith(RecipePrefix)

  /** A host input: a deduplication recipe (`dedup:kind:count:order`) and the data it generates, or JSON surface data. */
  enum Input {
    case Recipe(kind: Kind, count: Int, order: Order, value: CanonicalValue)
    case Surface(value: CanonicalValue)
  }

  /**
   * A host input from its text: a recipe (its prefix, then exactly three fields, refused in the order `gas_ratios.rs`
   * refuses them: their count, the count, its bijection, the kind, the order), or JSON surface data.
   */
  def parse(text: String): Either[Error, Input] =
    if (!isRecipe(text)) JsonSurface.parse(text).bimap(Error.Surface(_), Input.Surface(_))
    else
      text.drop(RecipePrefix.length).split(":", -1).toList match {
        case kindText :: count :: orderText :: Nil => recipe(kindText, count, orderText)
        case fields                                => Left(Error.RecipeFields(fields.size))
      }

  private def recipe(kindText: String, count: String, orderText: String): Either[Error, Input] =
    for {
      n <- count.toIntOption.filter(n => n > 0 && n <= (1 << 24)).toRight(Error.Count(Preview.of(count)))
      _ <- Either.cond(BigInt(n).gcd(BigInt(104729)) == 1, (), Error.NonBijective(n))
      k <- kind(kindText)
      o <- order(orderText)
      values <- k match {
        case Kind.Integer      => Right(Vector.tabulate(n)(i => CInt(index(i, n, o).toLong)))
        case Kind.ShortText    => textValues(n, o, "")
        case Kind.CommonPrefix => textValues(n, o, "k" * 1024)
      }
      array    <- CanonicalValue.array(values).leftMap(Error.Canonical(_))
      expected <- CanonicalValue.array(values.take(32)).leftMap(Error.Canonical(_))
      fields = Vector("a0" -> array, "a1" -> array) ++ Option.when(o == Order.Repeated)("a2" -> expected)
      data <- CanonicalValue.map(fields).leftMap(Error.Canonical(_))
    } yield Input.Recipe(k, n, o, data)

  def read(text: String): Either[Error, CanonicalValue] =
    parse(text).map {
      case Input.Recipe(_, _, _, value) => value
      case Input.Surface(value)         => value
    }
}
