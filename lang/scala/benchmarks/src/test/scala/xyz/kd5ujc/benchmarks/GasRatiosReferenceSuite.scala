package xyz.kd5ujc.benchmarks

import xyz.kd5ujc.core.canonical.Preview

import weaver.SimpleIOSuite

import GasRatios.Reference
import GasRatios.Reference.{Settings, Violation}

/** The calibration's configuration check reads effective settings, so a later flag cannot override the reference. */
object GasRatiosReferenceSuite extends SimpleIOSuite {

  private val reference =
    Settings(
      javaFeature = 21,
      initialHeap = Reference.Heap.bytes,
      maxHeap = Reference.Heap.bytes,
      preTouch = true,
      serial = true,
      activeProcessorCount = -1L,
      collectors = Reference.Collectors,
      allowedCpus = Some(1)
    )

  pureTest("the reference configuration passes, and is named") {
    expect
      .same(Right(Reference.Verified(Reference.Heap)), Reference.verify(reference))
      .and(
        expect.same(
          "-Xms4g -Xmx4g -XX:+UseSerialGC -XX:+AlwaysPreTouch; Java 21; collectors Copy, MarkSweepCompact; 1 CPU",
          Reference.Verified(Reference.Heap).label
        )
      )
  }

  pureTest("a declared capacity heap is verified exactly and named in place of the reference's") {
    val twelve = GasRatios.Heap(12)
    val large = reference.copy(initialHeap = 12L << 30, maxHeap = 12L << 30)
    expect
      .same(Right(Reference.Verified(twelve)), Reference.verify(large, twelve))
      .and(
        expect.same(
          "-Xms12g -Xmx12g -XX:+UseSerialGC -XX:+AlwaysPreTouch; Java 21; collectors Copy, MarkSweepCompact; 1 CPU",
          Reference.Verified(twelve).label
        )
      )
      .and(
        expect.same(Left(List(Violation.HeapSize(12L << 30, 4L << 30, 4L << 30))), Reference.verify(reference, twelve).left.map(_.toList))
      )
      .and(expect.same(Left(List(Violation.HeapSize(4L << 30, 12L << 30, 12L << 30))), Reference.verify(large).left.map(_.toList)))
  }

  pureTest("a heap argument is whole GiB from 1 to 64, refused with its exact text otherwise") {
    expect
      .same(Right(GasRatios.Heap(12)), GasRatios.Heap.parse("12"))
      .and(expect.same(Right(64L << 30), GasRatios.Heap.parse("64").map(_.bytes)))
      .and(expect.same(Left(GasRatios.Error.HeapArgument(Preview.of("0"))), GasRatios.Heap.parse("0")))
      .and(expect.same(Left(GasRatios.Error.HeapArgument(Preview.of("65"))), GasRatios.Heap.parse("65")))
      .and(expect.same(Left(GasRatios.Error.HeapArgument(Preview.of("12g"))), GasRatios.Heap.parse("12g")))
  }

  pureTest("a deduplication recipe takes its exact expectation from its operation, and refuses any other group") {
    def dedupCase(group: String) =
      GasCases.GasCase(s"dedup/$group", group, "{\"unique\":[{\"var\":\"a0\"}]}", "{\"var\":\"a0\"}", "dedup:int:5:ascending", 0L)
    val surface = GasCases.GasCase("surface", "unique", "{\"unique\":[{\"var\":\"a0\"}]}", "{\"var\":\"a0\"}", "{\"a0\":[1,1]}", 0L)
    expect
      .same(Right(Some(GasRatios.Expectation.FirstOccurrences)), GasRatios.prepare(dedupCase("unique")).map(_.dedup))
      .and(expect.same(Right(Some(GasRatios.Expectation.Holds)), GasRatios.prepare(dedupCase("intersect")).map(_.dedup)))
      .and(expect.same(Right(None), GasRatios.prepare(surface).map(_.dedup)))
      .and(
        expect.same(
          Left(GasRatios.Error.DedupGroup("dedup/sha256", Preview.of("sha256"))),
          GasRatios.prepare(dedupCase("sha256")).map(_.dedup)
        )
      )
      .and(
        expect.same(
          Left(GasRatios.Error.DedupGroup("dedup/getKey", Preview.of("getKey"))),
          GasRatios.prepare(dedupCase("getKey")).map(_.dedup)
        )
      )
  }

  pureTest("each override has its exact ordered reference violations") {
    val g1 = Set("G1 Young Generation", "G1 Old Generation")
    val overrides = List(
      reference.copy(preTouch = false)       -> List(Violation.HeapNotPretouched),
      reference.copy(maxHeap = 5L << 30)     -> List(Violation.HeapSize(Reference.Heap.bytes, Reference.Heap.bytes, 5L << 30)),
      reference.copy(initialHeap = 2L << 30) -> List(Violation.HeapSize(Reference.Heap.bytes, 2L << 30, Reference.Heap.bytes)),
      reference
        .copy(activeProcessorCount = 1L, allowedCpus = Some(16)) -> List(Violation.ProcessorOverride(1L), Violation.CpuAffinity(Some(16))),
      reference.copy(activeProcessorCount = 1L)                  -> List(Violation.ProcessorOverride(1L)),
      reference.copy(allowedCpus = Some(16))                     -> List(Violation.CpuAffinity(Some(16))),
      reference.copy(allowedCpus = None)                         -> List(Violation.CpuAffinity(None)),
      reference.copy(serial = false, collectors = g1)            -> List(Violation.Collector(false, g1)),
      reference.copy(javaFeature = 17)                           -> List(Violation.JavaVersion(17))
    )
    overrides.foldLeft(success) {
      case (acc, (settings, expected)) => acc.and(expect.same(Left(expected), Reference.verify(settings).left.map(_.toList)))
    }
  }

  pureTest("gas case input reports the exact invalid field and preserves valid fields") {
    val valid = GasCases.GasCase("name", "group", "program", "baseline", "data", -2L)
    expect
      .same(Right(valid), GasRatios.parseCase(valid.line))
      .and(expect.same(Left(GasRatios.Error.FieldCount(2)), GasRatios.parseCase("name\tgroup")))
      .and(
        expect
          .same(Left(GasRatios.Error.InvalidAdjustment(Preview.of("x"))), GasRatios.parseCase("name\tgroup\tx\tprogram\tbaseline\tdata"))
      )
  }

  pureTest("case names are identities: a repeated name is refused with every repeated name, sorted") {
    def named(name: String) = GasCases.GasCase(name, "g", "p", "b", "d", 0L)
    val cases = List(named("b"), named("a"), named("b"), named("c"), named("a"))
    expect
      .same(Left(GasRatios.Error.DuplicateNames(List("a", "b"))), GasRatios.distinct(cases))
      .and(expect.same(Right(cases.take(2)), GasRatios.distinct(cases.take(2))))
  }

  pureTest("a CPU list counts its CPUs") {
    expect
      .same(Some(1), Reference.cpuCount("4"))
      .and(expect.same(Some(1), Reference.cpuCount(" 7\t")))
      .and(expect.same(Some(4), Reference.cpuCount("0-3")))
      .and(expect.same(Some(6), Reference.cpuCount("0-3,8,10")))
      .and(expect.same(None, Reference.cpuCount("3-1")))
      .and(expect.same(None, Reference.cpuCount("x")))
  }
}
