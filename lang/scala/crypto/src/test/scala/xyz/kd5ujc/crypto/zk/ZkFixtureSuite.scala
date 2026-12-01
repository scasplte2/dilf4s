package xyz.kd5ujc.crypto.zk

import cats.syntax.all._

import xyz.kd5ujc.crypto.zk.ZkVectors.{Sp1Field, Sp1Fixture, Sp1Proof}
import xyz.kd5ujc.crypto.{FixtureInvariant, FixtureViolation}

import io.circe.Json
import io.circe.syntax._
import scodec.bits.ByteVector
import weaver.SimpleIOSuite

/** The SP1 fixtures are read once, through one typed reader, before any field is read by position. */
object ZkFixtureSuite extends SimpleIOSuite {

  private def fixture(vkey: String, values: String, proof: String): Json =
    Json.obj("vkey" -> vkey.asJson, "publicValues" -> values.asJson, "proofBytes" -> proof.asJson)

  private def read(json: Json): Either[Throwable, Sp1Proof] = Either.catchNonFatal(ZkVectors.sp1ProofOf(Sp1Fixture.Premium, json))

  pureTest("an SP1 fixture has a 32-byte key, non-empty public values and a full-width proof, or a typed violation names the field") {
    val (key, values, proof) = ("0x" + "00" * 32, "0x01", "0x" + "00" * 356)
    def violation(reason: FixtureInvariant) = Left(FixtureViolation(reason))
    val cases = Vector(
      fixture("0x" + "00" * 31, values, proof) -> violation(FixtureInvariant.Sp1Width(Sp1Fixture.Premium, Sp1Field.Vkey, 32, 31)),
      fixture(key, "0x", proof)                -> violation(FixtureInvariant.Sp1Empty(Sp1Fixture.Premium, Sp1Field.PublicValues)),
      fixture(key, values, "0x" + "00" * 355)  -> violation(FixtureInvariant.Sp1Width(Sp1Fixture.Premium, Sp1Field.ProofBytes, 356, 355)),
      fixture("zz", values, proof)             -> violation(FixtureInvariant.Sp1Hex(Sp1Fixture.Premium, Sp1Field.Vkey)),
      fixture(key, "0xzz", proof)              -> violation(FixtureInvariant.Sp1Hex(Sp1Fixture.Premium, Sp1Field.PublicValues))
    )
    cases
      .foldLeft(expect.same(5, cases.size)) { case (acc, (json, refusal)) => acc.and(expect.same(refusal, read(json))) }
      .and(expect.same(Right(Sp1Proof(ByteVector.low(32), ByteVector(1), ByteVector.low(356))), read(fixture(key, values, proof))))
  }
}
