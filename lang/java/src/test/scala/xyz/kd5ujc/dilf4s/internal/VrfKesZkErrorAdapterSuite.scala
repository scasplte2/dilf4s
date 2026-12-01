package xyz.kd5ujc.dilf4s.internal

import xyz.kd5ujc.crypto.kes.KesError
import xyz.kd5ujc.crypto.vrf.{Vrf, VrfError}
import xyz.kd5ujc.crypto.zk.{Groth16Error, ZkError}
import xyz.kd5ujc.dilf4s.error.{Groth16Error => JGroth16, KesError => JKes, VrfError => JVrf, ZkError => JZk}
import xyz.kd5ujc.models.crypto_errors.{Groth16ErrorKind, KesErrorKind, VrfErrorKind, ZkErrorKind}

import weaver.FunSuite

/** The Java records render the native structured reasons at this boundary; their kinds stay the schema's. */
object VrfKesZkErrorAdapterSuite extends FunSuite {
  test("all VRF cases retain Java record kinds and render the subject, widths and hash-to-curve reason") {
    val cases: Vector[(VrfError, JVrf)] = Vector(
      VrfError.Malformed(VrfError.Subject.PublicKey(Vrf.Suite.Tai), 32, 31) ->
      new JVrf.Malformed("ECVRF-EDWARDS25519-SHA512-TAI public key", "expected 32 bytes, got 31"),
      VrfError.InvalidPublicKey    -> new JVrf.InvalidPublicKey(),
      VrfError.SmallOrderPublicKey -> new JVrf.SmallOrderPublicKey(),
      VrfError.InvalidGamma        -> new JVrf.InvalidGamma(),
      VrfError.NonCanonicalScalar  -> new JVrf.NonCanonicalScalar(),
      VrfError.ChallengeMismatch   -> new JVrf.ChallengeMismatch(),
      VrfError.KeyMismatch         -> new JVrf.KeyMismatch(),
      VrfError.HashToCurveFailed(VrfError.HashToCurveReason.CountersExhausted) ->
      new JVrf.HashToCurveFailed("no counter in 0..255 gave a curve point")
    )
    expect
      .same(VrfErrorKind.values.toVector, cases.map(_._1.kind))
      .and(expect.same(cases.map(_._2), cases.map(c => Errors.vrfError(c._1))))
      .and(expect.same(cases.map(_._1.kind.wire), cases.map(_._2.kind)))
  }

  test("all KES cases retain Java record kinds, periods, and render what was refused and where keys disagree") {
    val cases: Vector[(KesError, JKes)] = Vector(
      KesError.Malformed(KesError.MalformedReason.Depth(8, 7)) -> new JKes.Malformed("KES depth", "expected 0..7, got 8"),
      KesError.PeriodOutOfRange(64, 0, 64)                     -> new JKes.PeriodOutOfRange(64, 64),
      KesError.Exhausted(63)                                   -> new JKes.Exhausted(63),
      KesError.InconsistentKey(KesError.Inconsistency.LeafKey) -> new JKes.InconsistentKey("leaf seed and verifying key disagree")
    )
    expect
      .same(KesErrorKind.values.toVector, cases.map(_._1.kind))
      .and(expect.same(cases.map(_._2), cases.map(c => Errors.kesError(c._1))))
      .and(expect.same(cases.map(_._1.kind.wire), cases.map(_._2.kind)))
  }

  test("all BN254 and Groth16 cases retain Java record kinds and render their structured reasons") {
    val zk: Vector[(ZkError, JZk)] = Vector(
      ZkError.Malformed(ZkError.MalformedReason.Width(ZkError.Encoding.G2Point, 128, 127)) ->
      new JZk.Malformed("a G2 point must be 128 bytes, got 127"),
      ZkError.InvalidPoint(ZkError.PointReason.NotOnCurve(ZkError.Group.G1)) -> new JZk.InvalidPoint("G1 point is not on the curve")
    )
    val groth16: Vector[(Groth16Error, JGroth16)] = Vector(
      Groth16Error.Malformed(
        Groth16Error.MalformedReason.Curve(ZkError.Malformed(ZkError.MalformedReason.NonCanonical(ZkError.Coordinate.G1Y)))
      ) ->
      new JGroth16.Malformed("G1 y is not a canonical field element"),
      Groth16Error.InvalidProof(Groth16Error.InvalidReason.InputNotInField(0)) -> new JGroth16.InvalidProof("public input 0 is not in Fr"),
      Groth16Error.PairingCheckFailed                                          -> new JGroth16.PairingCheckFailed(),
      Groth16Error.Rejected(Groth16Error.Framing.ExitCode)                     -> new JGroth16.Rejected("non-zero exit code")
    )
    expect
      .same(ZkErrorKind.values.toVector, zk.map(_._1.kind))
      .and(expect.same(zk.map(_._2), zk.map(c => Errors.zkError(c._1))))
      .and(expect.same(zk.map(_._1.kind.wire), zk.map(_._2.kind)))
      .and(expect.same(Groth16ErrorKind.values.toVector, groth16.map(_._1.kind)))
      .and(expect.same(groth16.map(_._2), groth16.map(c => Errors.groth16Error(c._1))))
      .and(expect.same(groth16.map(_._1.kind.wire), groth16.map(_._2.kind)))
  }
}
