package xyz.kd5ujc.core.canonical

import xyz.kd5ujc.core.canonical.CanonicalValue._
import xyz.kd5ujc.numerics.Ratio
import xyz.kd5ujc.test.fixture
import xyz.kd5ujc.test.stack.StackProbe

import weaver.SimpleIOSuite

/**
 * `Cbor.encodeWithin` writes a value by a walk that takes a few frames a level, which the depth bound keeps within half
 * a normal stack before anything has compiled: values as deep as a value may be, through every way the walk enters a
 * container (an array read by index and one read by its iterator, maps of one, two and more entries, in encoded-key
 * order and out of it), encode on the probe's stack to the old encoder's bytes, and a level more is refused when the
 * value is built.
 */
object EncodeWithinStackSuite extends SimpleIOSuite {

  private def arr(vs:  Vector[CanonicalValue]): CanonicalValue = CanonicalValue.array(vs).fixture
  private def obj(kvs: List[(String, CanonicalValue)]): CanonicalValue = CanonicalValue.map(kvs).fixture

  private val wide: CanonicalValue = CanonicalValue.number(Ratio.of(BigInt(1) << 100, 3).fixture).fixture

  /** Each way into a container, around the value below it. */
  private val levels: List[(String, CanonicalValue => CanonicalValue)] = List(
    "arrays of one element"                   -> (v => arr(Vector(v))),
    "arrays of 40 elements, the deepest last" -> (v => arr(Vector.fill(39)(CInt(7L)) :+ v)),
    "maps of one entry"                       -> (v => obj(List("k" -> v))),
    "maps of two entries out of order"        -> (v => obj(List("aa" -> v, "b" -> wide))),
    "maps of three entries in order"          -> (v => obj(List("a" -> CNull, "b" -> v, "c" -> True))),
    "maps of three entries out of order"      -> (v => obj(List("aa" -> v, "b" -> wide, "c" -> CInt(-1L)))),
    "arrays and maps of three entries in turn" -> (v =>
      if (v.depth % 2 == 0) arr(Vector(v, wide)) else obj(List("\ud83d\ude00" -> v, "\ue000a" -> CNull, "b" -> CInt(1L)))
    )
  )

  /** `levels` containers of one way around a byte string. */
  private def nested(level: CanonicalValue => CanonicalValue, levels: Int): CanonicalValue =
    (1 to levels).foldLeft[CanonicalValue](CBytes(scodec.bits.ByteVector(1, 2, 3)))((v, _) => level(v))

  test("a value as deep as the bound encodes on half a normal stack through every way into a container") {
    val deepest = levels.map { case (name, level) => (name, nested(level, CanonicalValue.MaxDepth)) }
    val expected = deepest.map { case (name, v) => (name, v.depth, Right(BufferedCbor.encode(v))) }
    StackProbe.fits("the bound")(deepest.map { case (name, v) => (name, v.depth, Cbor.encodeWithin(v, Cbor.MaxEncodedBytes)) }) { encoded =>
      expect
        .same(expected, encoded)
        .and(expect.same(List.fill(levels.size)(CanonicalValue.MaxDepth), encoded.map(_._2)))
    }
  }

  // a value built past the bound would be too deep to render, so only its depth is compared
  pureTest("a level more is refused when the value is built") {
    val refused = levels.map { case (name, _) => (name, Left(CanonicalError.DepthExceeded(CanonicalValue.MaxDepth))) }
    val built = levels.map {
      case (name, level) =>
        val atBound = nested(level, CanonicalValue.MaxDepth)
        val past: Either[CanonicalError, CanonicalValue] = atBound match {
          case CArray(_) => CanonicalValue.array(Vector(atBound))
          case _         => CanonicalValue.map(List("k" -> atBound))
        }
        (name, past.map(_.depth))
    }
    expect.same(refused, built)
  }
}
