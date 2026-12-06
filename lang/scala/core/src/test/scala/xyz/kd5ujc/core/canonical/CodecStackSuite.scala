package xyz.kd5ujc.core.canonical

import cats.syntax.all._

import xyz.kd5ujc.models.jlvm.{JlvmArray, JlvmExpr, JlvmMap, JlvmNull, JlvmVarAt}
import xyz.kd5ujc.test.stack.StackProbe

import weaver.SimpleIOSuite

/**
 * A model's encoder checks its level before each descent and refuses at the depth bound (conformance.md section 4), as
 * Rust's and Go's do: a model nested 20,000 deep by a caller, through a record, an array or a map of text keys, is
 * refused with the bound, on half a normal stack, before any of it past the bound is read.
 */
object CodecStackSuite extends SimpleIOSuite {

  private val Deep = 20000

  private val refused = Left(CanonicalError.DepthExceeded(CanonicalValue.MaxDepth))

  /** `n` nodes, each holding the one below it, over `{}`; a map's entries can be refused, so its chain is an `Either`. */
  private def chain(n: Int)(node: JlvmExpr => Either[CanonicalError, JlvmExpr]): Either[CanonicalError, JlvmExpr] =
    (1 to n).foldLeft((JlvmNull(): JlvmExpr).asRight[CanonicalError])((below, _) => below.flatMap(node))

  private val record: JlvmExpr => Either[CanonicalError, JlvmExpr] = e => JlvmVarAt(e, None).asRight
  private val array: JlvmExpr => Either[CanonicalError, JlvmExpr] = e => JlvmArray(Vector(e)).asRight
  private val map: JlvmExpr => Either[CanonicalError, JlvmExpr] = e => CanonicalEntries.from(List("a" -> e)).map(JlvmMap(_))

  private def encoded(n: Int)(node: JlvmExpr => Either[CanonicalError, JlvmExpr]): Either[CanonicalError, Int] =
    chain(n)(node).flatMap(JlvmExpr.codec.encode).map(_.depth)

  test("a model 20,000 deep is refused at the bound: through a record, an array and a map") {
    StackProbe.fits("20,000 deep")(List(record, array, map).map(encoded(Deep)))(rs => expect.same(List.fill(3)(refused), rs))
  }

  test("a model as deep as the bound is encoded, and one a node deeper refused") {
    // a record is a level a node; an array or a map of text keys two, the record holding it and itself
    val bounds =
      List((record, CanonicalValue.MaxDepth - 1), (array, CanonicalValue.MaxDepth / 2 - 1), (map, CanonicalValue.MaxDepth / 2 - 1))
    StackProbe.fits("the bound")(bounds.map { case (node, n) => (encoded(n)(node), encoded(n + 1)(node)) }) { rs =>
      expect.same(
        List(
          (Right(CanonicalValue.MaxDepth), refused),
          (Right(CanonicalValue.MaxDepth - 1), refused),
          (Right(CanonicalValue.MaxDepth - 1), refused)
        ),
        rs
      )
    }
  }

  test("a codec mapped, or deferred, 20,000 times over encodes a step at a time") {
    val mapped = (1 to Deep).foldLeft(Codec.bool)((c, _) => c.imap(identity)(identity))
    val deferred = (1 to Deep).foldLeft(Codec.bool)((c, _) => Codec.defer(c))
    StackProbe.fits("20,000 codecs")((mapped.encode(true), deferred.encode(false))) { rs =>
      expect.same((Right(CanonicalValue.CBool(true)), Right(CanonicalValue.CBool(false))), rs)
    }
  }

  pureTest("an array is refused at the bound before its length is checked, and for its length a level above") {
    def at(n: Int) = (1 to n).toList.foldM(Codec.Level.Root)((level, _) => Codec.nested(level))
    val none = Codec.vector(Codec.bool, 0, Some(0))
    expect
      .same(refused, at(CanonicalValue.MaxDepth).flatMap(none.encodeAt(Vector(true), _).value.value))
      .and(
        expect.same(
          Left(Codec.mismatch(SchemaReason.ArrayLength(1L, 0, Some(0)))),
          at(CanonicalValue.MaxDepth - 1).flatMap(none.encodeAt(Vector(true), _).value.value)
        )
      )
      .and(expect.same(refused, at(CanonicalValue.MaxDepth + 1)))
  }
}
