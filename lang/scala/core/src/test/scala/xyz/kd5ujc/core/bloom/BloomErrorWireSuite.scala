package xyz.kd5ujc.core.bloom

import xyz.kd5ujc.core.canonical.WireProjection
import xyz.kd5ujc.models.{bloom_errors => wire}

import weaver.FunSuite

/** BloomError projects onto its generated wire view (bloom-errors.cddl), case by case, and the view round-trips. */
object BloomErrorWireSuite extends FunSuite {

  private def get[A](e: Either[BloomError, A]): A = e.fold(err => throw new AssertionError(s"expected parameters: $err"), identity)

  test("every Bloom refusal projects onto its wire view and round-trips through the generated codec") {
    val small = get(BloomParams(64, 1))
    val cases: List[(BloomError, wire.BloomError)] = List(
      BloomError.InvalidBits(1000, 64, 16777216)         -> wire.BloomError.InvalidBits(1000, 64, 16777216),
      BloomError.InvalidHashes(0, 32)                    -> wire.BloomError.InvalidHashes(0, 32),
      BloomError.Mismatch(BloomParams.Ledger2048, small) -> wire.BloomError.Mismatch(2048, 4, 64, 1),
      BloomError.ByteLength(256, 3L)                     -> wire.BloomError.ByteLength(256, 3L),
      BloomError.InvalidFields                           -> wire.BloomError.InvalidFields,
      BloomError.InvalidShape                            -> wire.BloomError.InvalidShape
    )
    val project = WireProjection[BloomError, wire.BloomError]
    expect
      .same(wire.BloomErrorKind.values.toList, cases.map(_._2.kind))
      .and(expect.same(cases.map(_._2), cases.map(c => project.wire(c._1))))
      .and(
        expect.same(
          cases.map(c => Right(c._2)),
          cases.map(c => wire.BloomError.codec.encode(c._2).flatMap(wire.BloomError.codec.decoder.decode))
        )
      )
  }
}
