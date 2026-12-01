package xyz.kd5ujc.test

/**
 * Why a fixture a test builds from input it states is valid could not be built. Each case retains what went wrong as
 * the typed value itself, so a broken fixture fails with its exact cause; `getMessage` renders it for the test report
 * only. `fixture` names the fixture (a vector case, a file, a recipe) when the test has a name for it.
 */
sealed abstract class FixtureFault extends RuntimeException with Product with Serializable

object FixtureFault {

  /**
   * The API building the fixture refused it: `refusal` is that API's own typed error, unchanged. A refusal that is itself
   * an exception is also this fault's cause.
   */
  final case class Refused[+E](refusal: E, fixture: Option[String]) extends FixtureFault {
    override def getMessage: String = s"${fixture.fold("")(n => s"$n: ")}refused: $refusal"
    override def getCause: Throwable = refusal match {
      case cause: Throwable => cause
      case _                => super.getCause
    }
  }

  /** The fixture's input or an API's answer is not of the shape the fixture needs: `value` is what it was. */
  final case class Unexpected[+A](value: A, fixture: Option[String]) extends FixtureFault {
    override def getMessage: String = s"${fixture.fold("")(n => s"$n: ")}unexpected: $value"
  }

  /** The fixture's source has nothing the fixture needs. */
  final case class Absent(fixture: String) extends FixtureFault {
    override def getMessage: String = s"$fixture: absent"
  }
}

/*
 * The helpers below fail a test's fixture by throwing its typed fault, as a test framework expects of a fixture that
 * cannot be built. They live in shared-test, which compiles under the production purity gate, only so that every
 * module's tests share them; hence the narrow suppressions of its `throw` rules.
 */
extension [E, A](result: Either[E, A]) {

  /** The fixture's value, or [[FixtureFault.Refused]] carrying the refusal. */
  @SuppressWarnings(Array("org.wartremover.warts.Throw"))
  def fixture: A = result.fold(e => throw FixtureFault.Refused(e, None), identity) // scalafix:ok DisableSyntax.throw

  /** As [[fixture]], naming the fixture. */
  @SuppressWarnings(Array("org.wartremover.warts.Throw"))
  def fixtureAt(name: String): A = result.fold(e => throw FixtureFault.Refused(e, Some(name)), identity) // scalafix:ok DisableSyntax.throw
}

/** Fails a fixture whose input or answer has another shape than it needs, with [[FixtureFault.Unexpected]]. */
@SuppressWarnings(Array("org.wartremover.warts.Throw"))
def unexpected[A](value: A, fixture: String): Nothing =
  throw FixtureFault.Unexpected(value, Some(fixture)) // scalafix:ok DisableSyntax.throw

/** Fails a fixture whose source has nothing it needs, with [[FixtureFault.Absent]]. */
@SuppressWarnings(Array("org.wartremover.warts.Throw"))
def absent(fixture: String): Nothing = throw FixtureFault.Absent(fixture) // scalafix:ok DisableSyntax.throw
