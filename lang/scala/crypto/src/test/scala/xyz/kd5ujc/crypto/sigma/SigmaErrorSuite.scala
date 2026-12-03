package xyz.kd5ujc.crypto.sigma

import scala.compiletime.testing.{ErrorKind, typeCheckErrors}

import xyz.kd5ujc.core.canonical.{CanonicalValue, ValueKind, WireProjection}
import xyz.kd5ujc.crypto.sigma.SigmaError.{PointRole, PropositionReason}
import xyz.kd5ujc.models.crypto_errors

import scodec.bits.ByteVector
import weaver.FunSuite

object SigmaErrorSuite extends FunSuite {
  test("point decoding preserves its exact cause and role") {
    val inputs = Vector(
      ByteVector.empty                          -> Secp256k1Group.DecodeError.Width(33, 0),
      (ByteVector(4) ++ ByteVector.fill(32)(0)) -> Secp256k1Group.DecodeError.InvalidPrefix(4)
    )
    inputs.foldLeft(success) {
      case (acc, (bytes, cause)) =>
        val result = for {
          name  <- CanonicalValue.text("dlog")
          value <- CanonicalValue.map(Vector("type" -> name, "pk" -> CanonicalValue.CBytes(bytes)))
        } yield SigmaProp.decode(value)
        acc.and(expect.same(Right(Left(SigmaError.InvalidPoint(PointRole.PublicKey, cause))), result))
    }
  }

  test("a decoder's refusal and a foreign point are both NotOnCurve on the wire; the cause stays native") {
    val view = WireProjection[Secp256k1Group.DecodeError, crypto_errors.GroupDecodeReason]
    expect
      .same(crypto_errors.GroupDecodeReason.NotOnCurve, view.wire(Secp256k1Group.DecodeError.NotOnCurve(new IllegalArgumentException)))
      .and(expect.same(crypto_errors.GroupDecodeReason.NotOnCurve, view.wire(Secp256k1Group.DecodeError.ForeignPoint)))
  }

  test("proposition refusals distinguish identity, wrong field type and threshold bounds") {
    val wrongType = for {
      name  <- CanonicalValue.text("dlog")
      value <- CanonicalValue.map(Vector("type" -> name, "pk" -> CanonicalValue.CInt(7)))
    } yield SigmaProp.decode(value)
    expect
      .same(Left(SigmaError.InvalidProposition(PropositionReason.Identity(PointRole.PublicKey))), SigmaProp.dlog(Secp256k1Group.Identity))
      .and(
        expect.same(
          Right(Left(SigmaError.InvalidProposition(PropositionReason.PointBytes(PointRole.PublicKey, Some(ValueKind.Int))))),
          wrongType
        )
      )
      .and(
        expect.same(
          Left(SigmaError.InvalidProposition(PropositionReason.Threshold(0, 1))),
          SigmaProp.dlog(Secp256k1Group.Generator).flatMap(p => SigmaProp.threshold(0, Vector(p)))
        )
      )
  }

  test("typed sigma constructor positive controls compile") {
    val accepted = List(
      typeCheckErrors("import xyz.kd5ujc.crypto.sigma.*; SigmaError.InvalidProposition(SigmaError.PropositionReason.EmptyChildren)"),
      typeCheckErrors(
        "import xyz.kd5ujc.crypto.sigma.*; SigmaError.InvalidPoint(SigmaError.PointRole.G, Secp256k1Group.DecodeError.ForeignPoint)"
      )
    )
    expect.same(2, accepted.size).and(expect.same(0, accepted.flatten.size))
  }

  test("string-taking sigma constructors are unavailable, natively and in the generated wire view") {
    val proposition = typeCheckErrors("xyz.kd5ujc.crypto.sigma.SigmaError.InvalidProposition(\"bad\")")
    val point = typeCheckErrors("xyz.kd5ujc.crypto.sigma.SigmaError.InvalidPoint(\"pk\", \"bad\")")
    val viewProposition = typeCheckErrors("xyz.kd5ujc.models.crypto_errors.SigmaError.InvalidProposition(\"bad\")")
    val viewPoint = typeCheckErrors("xyz.kd5ujc.models.crypto_errors.SigmaError.InvalidPoint(\"pk\", \"bad\")")
    expect
      .same(List(ErrorKind.Typer), proposition.map(_.kind))
      .and(expect.same(List(ErrorKind.Typer, ErrorKind.Typer), point.map(_.kind)))
      .and(expect.same(List(ErrorKind.Typer), viewProposition.map(_.kind)))
      .and(expect.same(List(ErrorKind.Typer, ErrorKind.Typer), viewPoint.map(_.kind)))
  }
}
