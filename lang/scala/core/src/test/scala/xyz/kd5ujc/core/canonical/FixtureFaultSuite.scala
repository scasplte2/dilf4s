package xyz.kd5ujc.core.canonical

import cats.effect.IO

import xyz.kd5ujc.test.{FixtureFault, absent, fixture, fixtureAt, unexpected}

import weaver.SimpleIOSuite

/** The shared fixture helpers fail a broken fixture with its typed fault, retaining the refusal or value unchanged. */
object FixtureFaultSuite extends SimpleIOSuite {

  private val refused: Either[CanonicalError, CanonicalValue] = CanonicalValue.text("\ud800")

  test("a refused fixture fails with the refusal itself") {
    IO(refused.fixture).attempt.map { r =>
      expect
        .same(Left(CanonicalError.UnpairedSurrogate), refused)
        .and(expect.same(Left(FixtureFault.Refused(CanonicalError.UnpairedSurrogate, None)), r))
    }
  }

  test("a named refused fixture keeps its name beside the refusal") {
    IO(refused.fixtureAt("a lone surrogate")).attempt.map { r =>
      expect.same(Left(FixtureFault.Refused(CanonicalError.UnpairedSurrogate, Some("a lone surrogate"))), r)
    }
  }

  test("a refusal that is an exception is the fault's cause, the same instance") {
    val foreign = new IllegalStateException("foreign")
    IO((Left(foreign): Either[IllegalStateException, Unit]).fixture).attempt.map { r =>
      expect
        .same(Left(FixtureFault.Refused(foreign, None)), r)
        .and(expect(r.left.exists(_.getCause eq foreign), "the cause is the refusal itself"))
    }
  }

  test("a refusal that is not an exception leaves the fault without a cause") {
    IO(refused.fixture).attempt.map { r =>
      expect
        .same(Left(FixtureFault.Refused(CanonicalError.UnpairedSurrogate, None)), r)
        .and(expect(r.left.exists(e => Option(e.getCause).isEmpty), "no cause"))
    }
  }

  pureTest("an accepted fixture is its value") {
    expect.same(CanonicalValue.CNull, (Right(CanonicalValue.CNull): Either[CanonicalError, CanonicalValue]).fixture)
  }

  test("a fixture of another shape fails with the value it was") {
    IO(unexpected(CanonicalValue.CNull, "a text field")).attempt.map { r =>
      expect.same(Left(FixtureFault.Unexpected(CanonicalValue.CNull, Some("a text field"))), r)
    }
  }

  test("a fixture whose source lacks it fails as absent") {
    IO(absent("a valid proof")).attempt.map(r => expect.same(Left(FixtureFault.Absent("a valid proof")), r))
  }
}
