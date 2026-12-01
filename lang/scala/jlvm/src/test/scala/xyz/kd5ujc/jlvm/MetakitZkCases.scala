package xyz.kd5ujc.jlvm

import java.nio.charset.StandardCharsets.UTF_8

import cats.effect.{IO, Resource}

import io.circe.{Decoder, DecodingFailure, Json, parser}

/**
 * metakit's zk conformance cases (lang/scala/jlvm/src/test/resources/vectors/jlvm_zk_from_metakit.json), decoded into
 * typed values as they are read: an unknown operation, error kind or status fails the read, never a later lookup.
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

  private def wire[A](what: String, of: String => Option[A]): Decoder[A] =
    Decoder.instance(c => c.as[String].flatMap(s => of(s).toRight(DecodingFailure(s"unknown $what: $s", c.history))))

  private given Decoder[JlvmErrorKind] = wire("JLVM error kind", JlvmErrorKind.fromWire)
  private given Decoder[Op] = wire("operation", Op.fromWire)
  private given Decoder[Provenance] = wire("status", s => Provenance.values.find(_.wire == s))

  private given Decoder[Case] =
    Decoder.forProduct7("category", "op", "args", "expected", "error", "status", "note")(Case.apply)

  /** Every case, in file order; the read fails with circe's own failure on a case it cannot decode. */
  val cases: IO[Vector[Case]] =
    Resource
      .fromAutoCloseable(IO.blocking(getClass.getResourceAsStream("/vectors/jlvm_zk_from_metakit.json")))
      .use(in => IO.blocking(new String(in.readAllBytes(), UTF_8)))
      .flatMap(text => IO.fromEither(parser.parse(text).flatMap(_.hcursor.downField("cases").as[Vector[Case]])))
}
