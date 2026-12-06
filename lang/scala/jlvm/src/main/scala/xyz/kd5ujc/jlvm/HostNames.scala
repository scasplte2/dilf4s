package xyz.kd5ujc.jlvm

import scala.annotation.tailrec
import scala.collection.immutable.TreeSet

import xyz.kd5ujc.core.canonical.{CanonicalValue, Preview}

/**
 * The names of a host's bindings (jlvm.md section 4.1), as the host map gives them. A map whose ordering tells apart
 * two keys that are the same text (a `TreeMap`'s, say) holds a name twice, and a string can hold a lone surrogate,
 * which is no text. Names are compared, never hashed.
 */
object HostNames {

  /**
   * Code-point order, a lone surrogate ranking as its own code point (the order of the names' WTF-8 encodings, as
   * TypeScript's `compareCodePoints` orders them). For text it is UTF-8 byte order; it also decides which of several
   * names that are not text is refused.
   */
  object Order extends Ordering[String] {
    def compare(a: String, b: String): Int = {
      @tailrec
      def go(i: Int): Int =
        if (i >= a.length || i >= b.length) Integer.compare(a.length - i, b.length - i)
        else {
          val (x, y) = (a.codePointAt(i), b.codePointAt(i))
          if (x != y) Integer.compare(x, y) else go(i + Character.charCount(x))
        }
      go(0)
    }
  }

  /** The first name found again in `names`' iteration order: the same text as an earlier one. None past it is read. */
  def repeated(names: Iterable[String]): Option[String] =
    names.iterator
      .scanLeft((TreeSet.empty[String], Option.empty[String])) { case ((seen, _), name) => (seen + name, Option.when(seen(name))(name)) }
      .collectFirst { case (_, Some(name)) => name }

  /** The first of `names`, in code-point order ([[Order]]), that is not text: it holds a lone surrogate. */
  def notText(names: Iterable[String]): Option[String] =
    names.iterator.filter(CanonicalValue.text(_).isLeft).minOption(using Order)

  /**
   * Why an evaluation refuses its host bindings before it compiles or runs (jlvm.md section 4.1): a name given twice
   * (`Malformed` `DuplicateBinding`), then a name that is not text, the first in code-point order (`Malformed`
   * `BindingName`, previewed).
   */
  def refusal(names: Iterable[String]): Option[JlvmError] =
    repeated(names)
      .map(_ => JlvmError.Malformed(JlvmError.MalformedReason.DuplicateBinding))
      .orElse(notText(names).map(n => JlvmError.Malformed(JlvmError.MalformedReason.BindingName(Preview.of(n)))))
}
