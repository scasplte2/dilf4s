package xyz.kd5ujc.jlvm

import java.nio.charset.StandardCharsets.UTF_8

import cats.effect.{IO, Resource}
import cats.syntax.all._

import xyz.kd5ujc.core.canonical.Preview

import io.circe.{Decoder, Json, parser}

/**
 * metakit's zk conformance cases (lang/scala/jlvm/src/test/resources/vectors/jlvm_zk_from_metakit.json), decoded into
 * typed values as they are read. A JSON shape circe cannot decode fails with circe's own failure; an operation, error
 * kind or status the file names that is not one fails with a [[FixtureShape]] naming the row, the field and the text.
 */
object MetakitZkCases {

  /** Whether a metakit case is reproduced as metakit gives it, or adapted to dilf4s's definition. */
  enum Provenance(val wire: String) {
    case Ported extends Provenance("ported")
    case Adapted extends Provenance("adapted")
  }

  final case class Case(
    category: String,
    op:       Op,
    args:     Vector[Json],
    expected: Option[Json],
    error:    Option[JlvmErrorKind],
    status:   Provenance,
    note:     Option[String]
  )

  /** A row as the file writes it: its names are text until they are resolved. */
  private final case class Row(
    category: String,
    op:       String,
    args:     Vector[Json],
    expected: Option[Json],
    error:    Option[String],
    status:   String,
    note:     Option[String]
  )

  private given Decoder[Row] =
    Decoder.forProduct7("category", "op", "args", "expected", "error", "status", "note")(Row.apply)

  private def resolve(index: Int, r: Row): Either[FixtureShape, Case] = {
    def named[A](field: MetakitField, wire: String, of: String => Option[A]): Either[FixtureShape, A] =
      of(wire).toRight(FixtureShape.UnknownName(index, field, Preview.of(wire)))
    (
      named(MetakitField.Op, r.op, Op.fromWire),
      r.error.traverse(named(MetakitField.Error, _, JlvmErrorKind.fromWire)),
      named(MetakitField.Status, r.status, s => Provenance.values.find(_.wire == s))
    ).mapN((op, error, status) => Case(r.category, op, r.args, r.expected, error, status, r.note))
  }

  /** Every case, in file order. */
  val cases: IO[Vector[Case]] =
    Resource
      .make(IO.blocking(Option(getClass.getResourceAsStream("/vectors/jlvm_zk_from_metakit.json"))))(in =>
        IO.blocking(in.foreach(_.close()))
      )
      .use(in =>
        IO.fromOption(in)(JlvmFixtureFailure(FixtureShape.MissingMetakitCases))
          .flatMap(s => IO.blocking(new String(s.readAllBytes(), UTF_8)))
      )
      .flatMap(text => IO.fromEither(parser.parse(text).flatMap(_.hcursor.downField("cases").as[Vector[Row]])))
      .flatMap(_.zipWithIndex.traverse { case (r, i) => resolve(i, r) }.leftMap(JlvmFixtureFailure(_)).liftTo[IO])
}

/** A metakit case's fields that name a closed set. */
enum MetakitField {
  case Op, Error, Status
}
