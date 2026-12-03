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
      .and(expect.same(JVrf.Kind.values.toVector.filterNot(_ == JVrf.Kind.TYPE_MISMATCH), cases.map(_._2.kind)))
  }

  test("all KES cases retain Java record kinds, periods, and render what was refused and where keys disagree") {
    val cases: Vector[(KesError, JKes)] = Vector(
      KesError.Malformed(KesError.MalformedReason.Depth(8, 7)) -> new JKes.Malformed(new JKes.MalformedReason.Depth(8, 7)),
      KesError.PeriodOutOfRange(64, 0, 64)                     -> new JKes.PeriodOutOfRange(64, 64),
      KesError.Exhausted(63)                                   -> new JKes.Exhausted(63),
      KesError.InconsistentKey(KesError.Inconsistency.LeafKey) -> new JKes.InconsistentKey(new JKes.Inconsistency.LeafKey())
    )
    expect
      .same(KesErrorKind.values.toVector, cases.map(_._1.kind))
      .and(expect.same(cases.map(_._2), cases.map(c => Errors.kesError(c._1))))
      .and(expect.same(JKes.Kind.values.toVector.filterNot(_ == JKes.Kind.TYPE_MISMATCH), cases.map(_._2.kind)))
  }

  test("every KES malformed reason and inconsistency is typed in Java, and rendered only by what() and message()") {
    import KesError.{Inconsistency, MalformedReason, Subject, TreeRole}
    val malformed: Vector[(MalformedReason, JKes.MalformedReason, String, String)] = Vector(
      (
        MalformedReason.Width(Subject.Seed, 32, 31),
        new JKes.MalformedReason.Width(JKes.Subject.SEED, 32, 31),
        "KES seed",
        "expected 32 bytes, got 31"
      ),
      (
        MalformedReason.Width(Subject.SigningKey, 1, 2),
        new JKes.MalformedReason.Width(JKes.Subject.SIGNING_KEY, 1, 2),
        "KES signing key",
        "expected 1 bytes, got 2"
      ),
      (
        MalformedReason.Width(Subject.VerifyingKey, 32, 0),
        new JKes.MalformedReason.Width(JKes.Subject.VERIFYING_KEY, 32, 0),
        "KES verifying key",
        "expected 32 bytes, got 0"
      ),
      (
        MalformedReason.Width(Subject.Signature, 64, 63),
        new JKes.MalformedReason.Width(JKes.Subject.SIGNATURE, 64, 63),
        "KES signature",
        "expected 64 bytes, got 63"
      ),
      (MalformedReason.Depth(8, 7), new JKes.MalformedReason.Depth(8, 7), "KES depth", "expected 0..7, got 8"),
      (MalformedReason.Height(31, 30), new JKes.MalformedReason.Height(31, 30), "KES height", "expected 0..30, got 31"),
      (
        MalformedReason.Heights(-1, 0, 30),
        new JKes.MalformedReason.Heights(-1, 0, 30),
        "KES heights",
        "expected non-negative heights summing to at most 30, got (-1, 0)"
      ),
      (
        MalformedReason.HashOutput(20, 32),
        new JKes.MalformedReason.HashOutput(20, 32),
        "KES hash",
        "the hash has a 20-byte output; at least 32 required"
      )
    )
    val inconsistent: Vector[(Inconsistency, JKes.Inconsistency)] = Vector(
      Inconsistency.RightSeed(3)                -> new JKes.Inconsistency.RightSeed(3),
      Inconsistency.RightSeedState(5, 2)        -> new JKes.Inconsistency.RightSeedState(5, 2),
      Inconsistency.ActiveSubtree(1)            -> new JKes.Inconsistency.ActiveSubtree(1),
      Inconsistency.LeafKey                     -> new JKes.Inconsistency.LeafKey(),
      Inconsistency.LeafNotErased(TreeRole.Sum) -> new JKes.Inconsistency.LeafNotErased(JKes.TreeRole.SUM),
      Inconsistency.ErasedLeaf(TreeRole.Super)  -> new JKes.Inconsistency.ErasedLeaf(JKes.TreeRole.SUPER),
      Inconsistency.ErasedLeaf(TreeRole.Sub)    -> new JKes.Inconsistency.ErasedLeaf(JKes.TreeRole.SUB),
      Inconsistency.UncertifiedSubtree          -> new JKes.Inconsistency.UncertifiedSubtree()
    )
    val malformedJava = malformed.map(m => Errors.kesError(KesError.Malformed(m._1)))
    val inconsistentJava = inconsistent.map(i => Errors.kesError(KesError.InconsistentKey(i._1)))
    expect
      .same(malformed.map(m => new JKes.Malformed(m._2)), malformedJava)
      .and(expect.same(malformed.map(m => (m._3, m._4)), malformed.map(m => (m._2.what, m._2.message))))
      .and(expect.same(malformed.map(m => (m._1.what, m._1.message)), malformed.map(m => (m._2.what, m._2.message))))
      .and(expect.same(inconsistent.map(i => new JKes.InconsistentKey(i._2)), inconsistentJava))
      .and(expect.same(inconsistent.map(_._1.message), inconsistent.map(_._2.message)))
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
      .and(expect.same(JZk.Kind.values.toVector.filterNot(_ == JZk.Kind.TYPE_MISMATCH), zk.map(_._2.kind)))
      .and(expect.same(Groth16ErrorKind.values.toVector, groth16.map(_._1.kind)))
      .and(expect.same(groth16.map(_._2), groth16.map(c => Errors.groth16Error(c._1))))
      .and(expect.same(JGroth16.Kind.values.toVector.filterNot(_ == JGroth16.Kind.TYPE_MISMATCH), groth16.map(_._2.kind)))
  }
}
