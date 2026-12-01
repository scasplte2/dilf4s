package xyz.kd5ujc.core.circe

import scala.compiletime.testing.{ErrorKind, typeCheckErrors}

import xyz.kd5ujc.core.canonical.CanonicalError.TypeMismatch
import xyz.kd5ujc.core.canonical.CanonicalValue.CNull
import xyz.kd5ujc.core.canonical.JsonDecoderReason.{Custom, MissingField, WrongType}
import xyz.kd5ujc.core.canonical.JsonPathSegment.{Index, Key}
import xyz.kd5ujc.core.canonical.SchemaReason.JsonDecoderRefusal
import xyz.kd5ujc.core.canonical._
import xyz.kd5ujc.test.fixture

import io.circe.DecodingFailure.Reason
import io.circe.{CursorOp, Decoder, DecodingFailure, Json}
import weaver.FunSuite

object CirceDecoderRefusalSuite extends FunSuite {

  private def refusing(failure: DecodingFailure): Either[CanonicalError, Unit] = {
    implicit val decoder: Decoder[Unit] = Decoder.instance(_ => Left(failure))
    CanonicalCirce.decode[Unit](CNull)
  }

  private def mismatch(reason: JsonDecoderReason, path: Option[JsonDecoderPath]): Either[CanonicalError, Unit] =
    Left(TypeMismatch(JsonDecoderRefusal(reason, path)))

  private def path(segments: JsonPathSegment*): Option[JsonDecoderPath] = Some(JsonDecoderPath.of(segments))

  // circe's history runs from the latest cursor operation back to the root
  private val history = List(CursorOp.MoveRight, CursorOp.DownArray, CursorOp.DownField("a"))

  // everything an error holds, through its products' fields and its collections
  private def held(x: Any): Vector[Any] = x match {
    case i: Iterable[?] => i.toVector.flatMap(held)
    case p: Product     => p +: p.productIterator.toVector.flatMap(held)
    case other          => Vector(other)
  }

  private def foreign(x: Any): Boolean = x match {
    case _: Json | _: DecodingFailure | _: Reason | _: CursorOp | _: Throwable => true
    case _                                                                     => false
  }

  test("each circe reason projects to its exact typed case, payload and path") {
    val cases = Vector(
      DecodingFailure(Reason.WrongTypeExpectation("Int", Json.fromString("x")), history) ->
      mismatch(WrongType(Preview.of("Int"), JsonKind.String), path(Key(Preview.of("a")), Index(1))),
      DecodingFailure(Reason.MissingField, List(CursorOp.DownField("b"))) -> mismatch(MissingField, path(Key(Preview.of("b")))),
      DecodingFailure(Reason.CustomReason("not a note"), Nil)             -> mismatch(Custom(Preview.of("not a note")), path()),
      DecodingFailure(Reason.MissingField, List(CursorOp.MoveUp))         -> mismatch(MissingField, None)
    )
    cases.foldLeft(expect.same(4, cases.size)) {
      case (acc, (failure, expected)) => acc.and(expect.same(expected, refusing(failure)))
    }
  }

  test("cursor histories read as circe reads them, each operation exactly") {
    import CursorOp._
    val a = Key(Preview.of("a"))
    val b = Key(Preview.of("b"))
    val cases = Vector(
      Nil                                  -> path(),
      List(DownField("a"))                 -> path(a),
      List(DownArray, DownField("a"))      -> path(a, Index(0)),
      List(MoveRight, DownArray)           -> path(Index(1)),
      List(MoveLeft, MoveRight, DownArray) -> path(Index(0)),
      List(DownN(5), DownField("a"))       -> path(a, Index(5)),
      List(Field("b"), DownField("a"))     -> path(b),
      List(MoveUp, DownField("a"))         -> path(),
      List(DeleteGoParent, DownField("a")) -> path(),
      List(MoveLeft, DownArray)            -> None,
      List(MoveRight, DownField("a"))      -> None,
      List(MoveLeft)                       -> None,
      List(MoveUp)                         -> None,
      List(DeleteGoParent)                 -> None,
      List(Field("b"))                     -> None,
      List(Field("b"), DownArray)          -> None,
      List(MoveRight, DownN(Int.MaxValue)) -> None
    )
    cases.foldLeft(expect.same(17, cases.size)) {
      case (acc, (history, expected)) =>
        val failure = DecodingFailure(Reason.MissingField, history)
        acc
          .and(expect.same(mismatch(MissingField, expected), refusing(failure)))
          // circe renders the root as empty text, and names no path where this projection names none
          .and(expect.same(failure.pathToRootString, expected.map(p => if (p.depth == 0) "" else p.short)))
    }
  }

  test("a cursor-built refusal's path is read from its history, as a history-built one's is") {
    val array = Json.arr(Json.Null, Json.Null)
    val within = DecodingFailure(Reason.MissingField, Json.obj("a" -> array).hcursor.downField("a").downN(1))
    // circe keeps a cursor's own position privately, and renders it where no history names one: left of an array's start
    val before = DecodingFailure(Reason.MissingField, array.hcursor.downArray.left)
    expect
      .same(mismatch(MissingField, path(Key(Preview.of("a")), Index(1))), refusing(within))
      .and(expect.same(Some(".a[1]"), within.pathToRootString))
      .and(expect.same(List(CursorOp.MoveLeft, CursorOp.DownArray), before.history))
      .and(expect.same(mismatch(MissingField, None), refusing(before)))
      .and(expect.same(Some("[-1]"), before.pathToRootString))
      .and(expect.same(Some(".a[1]"), DecodingFailure(Reason.MissingField, within.history).pathToRootString))
      .and(expect.same(None, DecodingFailure(Reason.MissingField, before.history).pathToRootString))
  }

  test("a cursor-built refusal's private position can differ from the path its history names") {
    // circe drops the array level from its kept position when a field is sought in an array's object element
    val cursor = Json.arr(Json.obj()).hcursor.downArray.downField("x")
    val built = DecodingFailure(Reason.MissingField, cursor)
    val replayed = DecodingFailure(Reason.MissingField, cursor.history)
    expect
      .same(List(CursorOp.DownField("x"), CursorOp.DownArray), built.history)
      .and(expect.same(mismatch(MissingField, path(Index(0), Key(Preview.of("x")))), refusing(built)))
      .and(expect.same(mismatch(MissingField, path(Index(0), Key(Preview.of("x")))), refusing(replayed)))
      .and(expect.same(Some(".x"), built.pathToRootString))
      .and(expect.same(Some("[0].x"), replayed.pathToRootString))
  }

  test("a decoder's absent texts, value, reason, history or steps are projected without throwing") {
    val absent = Option.empty[String].orNull
    val cases = Vector(
      DecodingFailure(Reason.WrongTypeExpectation(absent, Json.Null), Nil) -> mismatch(WrongType(Preview.of(""), JsonKind.Null), path()),
      DecodingFailure(Reason.WrongTypeExpectation("T", Option.empty[Json].orNull), Nil) ->
      mismatch(WrongType(Preview.of("T"), JsonKind.Null), path()),
      DecodingFailure(Reason.CustomReason(absent), Nil)                      -> mismatch(Custom(Preview.of("")), path()),
      DecodingFailure(Option.empty[Reason].orNull, Nil)                      -> mismatch(Custom(Preview.of("")), path()),
      DecodingFailure(Reason.MissingField, List(CursorOp.DownField(absent))) -> mismatch(MissingField, path(Key(Preview.of("")))),
      DecodingFailure(Reason.MissingField, List(CursorOp.Field(absent), CursorOp.DownField("a"))) ->
      mismatch(MissingField, path(Key(Preview.of("")))),
      DecodingFailure(Reason.MissingField, List(Option.empty[CursorOp].orNull)) -> mismatch(MissingField, None),
      DecodingFailure(Reason.MissingField, Option.empty[List[CursorOp]].orNull) -> mismatch(MissingField, None)
    )
    // a decoder may also refuse with no failure at all
    val all = cases :+ (Option.empty[DecodingFailure].orNull -> mismatch(Custom(Preview.of("")), None))
    all.foldLeft(expect.same(9, all.size)) {
      case (acc, (failure, expected)) => acc.and(expect.same(expected, refusing(failure)))
    }
  }

  test("a refused value is held by its JSON kind alone") {
    val cases = Vector(
      Json.Null                         -> JsonKind.Null,
      Json.True                         -> JsonKind.Boolean,
      Json.fromLong(7)                  -> JsonKind.Number,
      Json.fromString("seven")          -> JsonKind.String,
      Json.arr(Json.Null)               -> JsonKind.Array,
      Json.obj("k" -> Json.fromLong(7)) -> JsonKind.Object
    )
    cases.foldLeft(expect.same(JsonKind.values.toVector, cases.map(_._2))) {
      case (acc, (json, kind)) =>
        acc.and(
          expect.same(
            mismatch(WrongType(Preview.of("T"), kind), path()),
            refusing(DecodingFailure(Reason.WrongTypeExpectation("T", json), Nil))
          )
        )
    }
  }

  test("derived decoders' refusals project exactly, naming the member and the value's kind") {
    final case class Point(x: Long, y: Long)
    implicit val decoder: Decoder[Point] = io.circe.generic.semiauto.deriveDecoder[Point]
    val value = CanonicalJson.parse("""{"x":"a","y":1}""").fixture
    val missing = CanonicalJson.parse("""{"x":1}""").fixture
    val text = CanonicalJson.parse("\"a point\"").fixture
    expect
      .same(mismatch(Custom(Preview.of("Long")), path(Key(Preview.of("x")))), CanonicalCirce.decode[Point](value))
      .and(expect.same(mismatch(MissingField, path(Key(Preview.of("y")))), CanonicalCirce.decode[Point](missing)))
      .and(expect.same(mismatch(WrongType(Preview.of("object"), JsonKind.String), path()), CanonicalCirce.decode[Point](text)))
  }

  test("oversized expected names, custom reasons and paths are held only as bounded previews and a depth") {
    val large = "x" * (1 << 20)
    val deep = 1000
    val key = Key(Preview.of(large))
    val ops = List.fill(deep)(CursorOp.DownField(large))
    val cases = Vector(
      DecodingFailure(Reason.WrongTypeExpectation(large, Json.fromString(large)), ops) -> WrongType(Preview.of(large), JsonKind.String),
      DecodingFailure(Reason.MissingField, ops)                                        -> MissingField,
      DecodingFailure(Reason.CustomReason(large), ops)                                 -> Custom(Preview.of(large))
    )
    // a preview's head is at most MaxCodePoints code points, so at most twice that many UTF-16 units
    val maxHeldChars = (2 + JsonDecoderPath.MaxSegments) * 2 * Preview.MaxCodePoints
    cases.foldLeft(expect.same(3, cases.size)) {
      case (acc, (failure, reason)) =>
        val result = refusing(failure)
        val texts = held(result).collect { case s: String => s }
        val previews = held(result).collect { case p: Preview => p }
        val paths = held(result).collect { case p: JsonDecoderPath => p }
        acc
          .and(expect.same(mismatch(reason, Some(JsonDecoderPath.of(Vector.fill(deep)(key)))), result))
          .and(expect.same(Vector((JsonDecoderPath.MaxSegments, deep, true)), paths.map(p => (p.segments.size, p.depth, p.truncated))))
          .and(
            expect(
              previews.forall(p => p.head.codePointCount(0, p.head.length) == Preview.MaxCodePoints),
              "each preview keeps 32 code points"
            )
          )
          .and(expect(previews.forall(_.length == (1L << 20)), "each preview keeps the whole text's UTF-8 length"))
          .and(expect(texts.map(_.length).sum <= maxHeldChars, s"holds ${texts.map(_.length).sum} characters"))
          .and(expect(result.left.toOption.fold(0)(_.toString.length) <= 4 * maxHeldChars, "renders within a constant"))
    }
  }

  test("no circe value or foreign exception is reachable from the error") {
    // circe renders a thrown exception's stack trace as a custom reason: its preview keeps the trace's head
    val thrown = DecodingFailure.fromThrowable(new IllegalArgumentException("thrown"), history)
    val failures = Vector(
      DecodingFailure(Reason.WrongTypeExpectation("Int", Json.arr(Json.fromString("x" * 4096))), history) ->
      WrongType(Preview.of("Int"), JsonKind.Array),
      DecodingFailure(Reason.MissingField, history)           -> MissingField,
      DecodingFailure(Reason.CustomReason("custom"), history) -> Custom(Preview.of("custom")),
      thrown                                                  -> Custom(Preview.of(thrown.message))
    )
    val legacy = typeCheckErrors("""xyz.kd5ujc.core.canonical.SchemaReason.DecoderFailure(new RuntimeException("x"))""")
    val circeReason = typeCheckErrors(
      """xyz.kd5ujc.core.canonical.SchemaReason.JsonDecoderRefusal(io.circe.DecodingFailure.Reason.MissingField, None)"""
    )
    failures
      .foldLeft(expect.same(4, failures.size)) {
        case (acc, (failure, reason)) =>
          val result = refusing(failure)
          acc
            .and(expect.same(Vector.empty, held(result).filter(foreign)))
            .and(expect.same(mismatch(reason, path(Key(Preview.of("a")), Index(1))), result))
      }
      .and(expect.same("java.lang.IllegalArgumentExcepti", Preview.of(thrown.message).head))
      .and(expect.same(List(ErrorKind.Typer), legacy.map(_.kind)))
      .and(expect.same(List(ErrorKind.Typer), circeReason.map(_.kind)))
      .and(expect(held(Some(Vector(1 -> Json.Null))).exists(foreign), "the walk finds a nested circe value (positive control)"))
  }
}
