package xyz.kd5ujc.jlvm

import java.nio.charset.StandardCharsets.UTF_8

import cats.effect.{IO, Resource}
import cats.syntax.all._

import xyz.kd5ujc.core.canonical.CanonicalValue
import xyz.kd5ujc.core.canonical.CanonicalValue._
import xyz.kd5ujc.test.{FixtureFault, fixture, fixtureAt}

/**
 * The calling convention of the example contracts in `resources/programs`: a program reads
 * `{"state": ..., "call": {"method": ..., ...}}`, any read-only inputs the host resolves from chain state (as an Ergo
 * data input: `oracle`, an oracle pool's state), and the host bindings (`$sender`, the authenticated caller; `$ordinal`,
 * the snapshot ordinal, which deadlines count in; `$txHash`, what Ergo-style proofs sign), and returns
 * `{"state": next, "effects": [...]}` or `{"reject": reason}`. Every node sees the same inputs and bindings.
 *
 * Signed messages name their instance by an id in its state (`multisig_wallet`'s `wallet`, `oracle_pool`'s `pool`).
 * The host assigns each instance a unique id that no call can change, or signatures over one instance replay into
 * another with the same signers.
 */
object ContractHarness {

  enum StepError {
    case Evaluation(cause: JlvmError)
    case Rejected(reason: CanonicalValue)
    case MissingState
    case MissingResult
    case MissingEffects(rejection: Option[CanonicalValue])
    case InvalidResult(value: CanonicalValue)
  }

  def load(name: String): IO[Program] =
    Resource
      .fromAutoCloseable(IO.blocking(getClass.getResourceAsStream(s"/programs/$name.json")))
      .use(in => IO.blocking(new String(in.readAllBytes(), UTF_8)))
      .flatMap(text => Parser.parse(text).leftMap(FixtureFault.Refused(_, Some(name))).liftTo[IO])

  def value(json: String): CanonicalValue = JsonSurface.parse(json).fixtureAt(json)
  def text(s:     String): CanonicalValue = CanonicalValue.text(s).fixture

  final case class Contract(jlvm: Jlvm, program: Program, inputs: List[(String, CanonicalValue)] = Nil) {

    /** The same contract, reading these read-only inputs beside its state and call. */
    def withInputs(in: (String, CanonicalValue)*): Contract = copy(inputs = in.toList)

    def run(state: CanonicalValue, call: String, env: (String, CanonicalValue)*): Outcome =
      jlvm.evaluate(program, ContractHarness.data(state, call, inputs), env.toMap, Config())

    /** The next state, or a typed rejection or failure. */
    def next(state: CanonicalValue, call: String, env: (String, CanonicalValue)*): Either[StepError, CanonicalValue] =
      run(state, call, env*).result.leftMap(StepError.Evaluation(_)).flatMap {
        case CMap(m) if m.contains("state") => m.get("state").toRight(StepError.MissingState)
        case CMap(m) => m.get("reject").fold(StepError.MissingResult.asLeft[CanonicalValue])(r => StepError.Rejected(r).asLeft)
        case other   => StepError.InvalidResult(other).asLeft
      }

    def effects(state: CanonicalValue, call: String, env: (String, CanonicalValue)*): Either[StepError, CanonicalValue] =
      run(state, call, env*).result.leftMap(StepError.Evaluation(_)).flatMap {
        case CMap(m) => m.get("effects").toRight(StepError.MissingEffects(m.get("reject")))
        case other   => StepError.InvalidResult(other).asLeft
      }
  }

  def data(state: CanonicalValue, call: String, inputs: List[(String, CanonicalValue)]): CanonicalValue =
    CanonicalValue.map(("state" -> state) :: ("call" -> value(call)) :: inputs).fixture

  def render(v: CanonicalValue): String = JsonSurface.render(v).fixture

  def rejected(r: Either[StepError, CanonicalValue]): Boolean = r match {
    case Left(StepError.Rejected(_)) => true
    case _                           => false
  }
}
