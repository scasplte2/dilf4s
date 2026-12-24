package xyz.kd5ujc.jlvm.difffuzz

import java.io.{File, InputStream, OutputStream}
import java.lang.ProcessBuilder.Redirect
import java.nio.ByteBuffer
import java.nio.charset.CharacterCodingException
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.Path

import cats.effect.{IO, Ref, Resource}
import cats.syntax.all._

import scala.concurrent.duration._
import scala.jdk.CollectionConverters._

import xyz.kd5ujc.core.canonical.Preview

import scodec.bits.ByteVector

/** What a runner's output holds next. */
enum Output {

  /** A line, its newline read and dropped. */
  case Line(text: String)

  /** A line, its newline read, that is no UTF-8. */
  case Malformed(cause: CharacterCodingException)

  /** Bytes with no newline after them, where the output ended: a line cut short, whole though it may look. */
  case Unterminated(bytes: ByteVector)
  case End
}

/** A runner's standard output read a line at a time. `rest` is what was read past the last line given. */
final class Lines private (in: InputStream, rest: Ref[IO, ByteVector]) {

  private val more: IO[Option[ByteVector]] = IO.blocking {
    val buffer = new Array[Byte](1 << 16)
    val n = in.read(buffer)
    Option.when(n >= 0)(ByteVector(buffer, 0, n))
  }

  /** `seen` holds no newline, so a long line's bytes are each looked at once. */
  private def scan(seen: Vector[ByteVector], bytes: ByteVector): IO[Output] = {
    val head = bytes.takeWhile(_ != '\n'.toByte)
    if (head.size < bytes.size)
      rest
        .set(bytes.drop(head.size + 1))
        .as(
          Either
            .catchOnly[CharacterCodingException](
              UTF_8.newDecoder().decode(ByteBuffer.wrap(ByteVector.concat(seen :+ head).toArray)).toString
            )
            .fold(Output.Malformed(_), Output.Line(_))
        )
    else
      more.flatMap {
        case Some(next) => scan(seen :+ bytes, next)
        case None =>
          val left = ByteVector.concat(seen :+ bytes)
          rest.set(ByteVector.empty).as(if (left.isEmpty) Output.End else Output.Unterminated(left))
      }
  }

  val next: IO[Output] = rest.getAndSet(ByteVector.empty).flatMap(scan(Vector.empty, _))
}

object Lines {
  def apply(in: InputStream): IO[Lines] = Ref.of[IO, ByteVector](ByteVector.empty).map(new Lines(in, _))
}

/** A started runner: its process, the pipe to its standard input and the reader of its standard output. */
final case class Proc(process: Process, in: OutputStream, out: Lines)

/**
 * A runner in a child process (the Rust binary, or node on the TypeScript script), streamed to: a batch's lines are
 * written while its records are read, so neither pipe fills. A runner that dies, writes something that is not a
 * record, or takes longer than the batch's timeout is a fault of the case it was on: that case gets the fault, the
 * runner is restarted, and the rest of the batch runs again, so one crash never blames the cases after it. A runner that
 * goes wrong when no case is left to blame is a fault of the run, which [[finish]] gives.
 */
final class Child private (
  val lang: String,
  command:  List[String],
  cwd:      Path,
  log:      File,
  state:    Ref[IO, Option[Proc]],
  ended:    Ref[IO, Vector[Child.Error]]
) {

  private val start: IO[Proc] =
    IO.blocking {
      val p = new ProcessBuilder(command.asJava).directory(cwd.toFile).redirectError(Redirect.appendTo(log)).start()
      p
    }.flatMap(p => Lines(p.getInputStream).map(Proc(p, p.getOutputStream, _)))

  private val proc: IO[Proc] = state.get.flatMap(_.fold(start.flatTap(p => state.set(Some(p))))(IO.pure))

  /** Stops the runner, if it runs; the next batch starts a fresh one. */
  val stop: IO[Unit] =
    state
      .getAndSet(None)
      .flatMap(_.traverse_ { p =>
        IO.blocking {
          p.in.close()
          if (!p.process.waitFor(2, java.util.concurrent.TimeUnit.SECONDS)) Child.kill(p.process)
        }.attempt.void
      })

  /** Kills a runner that is not to be used again, which ends any read of it or write to it. */
  private def discard(p: Proc): IO[Unit] = state.set(None) *> IO.blocking(Child.kill(p.process))

  private def why(p: Proc, within: Long = 2): IO[Child.Termination] =
    IO.blocking(
      if (p.process.waitFor(within, java.util.concurrent.TimeUnit.SECONDS)) Child.Termination.Exited(p.process.exitValue())
      else Child.Termination.Hung
    )

  /**
   * Ends the runner as a run's end does, by closing its input, and gives what went wrong with no case to blame: a runner
   * that does not exit, exits with a failure, or wrote more than it was asked for, and what [[once]] left. A runner the driver
   * killed is not running, so its exit is never one of these.
   */
  val finish: IO[Vector[Child.Error]] =
    state
      .getAndSet(None)
      .flatMap {
        case None => IO.pure(Vector.empty)
        case Some(p) =>
          IO.blocking(p.in.close()).attempt *> why(p, 10).flatMap {
            case t @ (Child.Termination.Hung | Child.Termination.Killed(_)) =>
              IO.blocking(Child.kill(p.process)).as(Vector(Child.Error.Shutdown(t)))
            case t @ Child.Termination.Exited(code) =>
              p.out.next.attempt.map { left =>
                val surplus = left match {
                  case Right(Output.End)             => None
                  case Right(Output.Line(text))      => Some(Child.Error.Surplus(Preview.of(text)))
                  case Right(Output.Malformed(e))    => Some(Child.Error.NoRecord(t, Some(e), Child.Writing.Whole))
                  case Right(Output.Unterminated(b)) => Some(Child.Error.Surplus(Child.preview(b)))
                  case Left(cause)                   => Some(Child.Error.NoRecord(t, Some(cause), Child.Writing.Whole))
                }
                surplus.toVector ++ Option.when(code != 0)(Child.Error.Shutdown(t))
              }
          }
      }
      .flatMap(last => ended.getAndSet(Vector.empty).map(_ ++ last))

  /**
   * Kills the runner once `stall` passes with no record (a case that takes that long has hung), or once `deadline`
   * passes, and says which. Checked every 200 ms against the time of the last record.
   */
  private def watch(
    p:        Proc,
    last:     Ref[IO, FiniteDuration],
    killed:   Ref[IO, Option[Child.Kill]],
    stall:    FiniteDuration,
    deadline: FiniteDuration
  ): IO[Unit] = {
    def kill(why: Child.Kill): IO[Unit] = (killed.set(Some(why)) *> IO.blocking(Child.kill(p.process))).uncancelable
    (IO.sleep(200.millis) *> (IO.monotonic, last.get).tupled).flatMap {
      case (now, _) if now >= deadline   => kill(Child.Kill.Deadline)
      case (now, at) if now - at > stall => kill(Child.Kill.Stalled)
      case _                             => watch(p, last, killed, stall, deadline)
    }
  }

  /**
   * The records the runner gave, in order, up to the first line it did not answer, and how that ended ([[Child.verdict]]).
   * How the reading and the writing ended is each noted with whether the driver had stopped the runner by then, so what the
   * driver's own kill did is never taken for the runner's doing, nor what the runner did for the kill's.
   */
  private def once(lines: Vector[String], stall: FiniteDuration, deadline: FiniteDuration): IO[(Vector[String], Option[Child.Error])] =
    proc.flatMap { p =>
      def read(acc: Vector[String], last: Ref[IO, FiniteDuration]): IO[(Vector[String], Child.Reading)] =
        if (acc.size == lines.size) IO.pure(acc -> Child.Reading.Whole)
        else
          p.out.next.attempt.flatMap {
            case Left(cause)                       => IO.pure(acc -> Child.Reading.Failed(cause))
            case Right(Output.Malformed(cause))    => IO.pure(acc -> Child.Reading.Malformed(cause))
            case Right(Output.End)                 => IO.pure(acc -> Child.Reading.Ended)
            case Right(Output.Unterminated(bytes)) => IO.pure(acc -> Child.Reading.Unterminated(bytes))
            case Right(Output.Line(r))             => IO.monotonic.flatMap(last.set) *> read(acc :+ r, last)
          }
      for {
        last      <- IO.monotonic.flatMap(Ref.of[IO, FiniteDuration])
        killed    <- Ref.of[IO, Option[Child.Kill]](None)
        discarded <- Ref.of[IO, Boolean](false)
        stopped = (killed.get, discarded.get).mapN(_.isDefined || _)
        write = IO.blocking {
          lines.foreach(l => p.in.write((l + "\n").getBytes(UTF_8)))
          p.in.flush()
        }.attempt.flatMap {
          case Right(())   => IO.pure(Child.Writing.Whole)
          case Left(cause) => stopped.ifF(ifTrue = Child.Writing.Cut(cause), ifFalse = Child.Writing.Refused(cause))
        }
        dog    <- watch(p, last, killed, stall, deadline).start
        writer <- write.start
        leave = discarded.set(true) *> discard(p)
        result <- read(Vector.empty, last).flatMap {
          case (got, reading) =>
            // with every line answered the watchdog stays until the writer is done too: a runner that answers without reading
            // its input blocks the writer on a full pipe, and only the watchdog's kill frees it. It is
            // done before `killed` is read, so a runner that is kept is one it did not kill
            val whole = reading == Child.Reading.Whole
            for {
              _    <- (writer.joinWithNever *> dog.cancel).whenA(whole)
              kill <- killed.get <* dog.cancel
              // asked before the runner is stopped; one that answered everything and read it is asked nothing
              clean   <- if (whole) writer.joinWithNever.map(_ == Child.Writing.Whole) else IO.pure(false)
              how     <- if (clean) IO.pure(None) else kill.fold(why(p))(k => IO.pure(Child.Termination.Killed(k))).map(Some(_))
              _       <- leave.unlessA(clean && kill.isEmpty)
              writing <- writer.joinWithNever
              fault <- how.map(Child.verdict(reading, writing, kill, _)).getOrElse(Child.Verdict.Answered) match {
                case Child.Verdict.Answered      => IO.pure(None)
                case Child.Verdict.OfRun(error)  => ended.update(_ :+ error).as(None)
                case Child.Verdict.OfCase(error) => IO.pure(Some(error))
              }
            } yield got -> fault
        }.guarantee(dog.cancel)
      } yield result
    }

  /**
   * One reply per line: the record's line, or the runner's fault on it. A case taking over `stall` has hung. Once
   * `deadline` passes, the runner is stopped, the line it was on is [[Child.Error.CutOff]] and every line after it
   * [[Child.Error.Deadline]]: not blamed, however many hang, so a run never outlives its `--minutes`.
   */
  def run(
    lines:    Vector[String],
    stall:    FiniteDuration = 60.seconds,
    deadline: FiniteDuration = Child.Never
  ): IO[Vector[Either[Child.Error, String]]] =
    if (lines.isEmpty) IO.pure(Vector.empty)
    else
      IO.monotonic.flatMap { now =>
        if (now >= deadline) IO.pure(lines.map(_ => Child.Error.Deadline.asLeft))
        else
          once(lines, stall, deadline).flatMap {
            case (got, None) => IO.pure(got.map(_.asRight))
            case (got, Some(cut: Child.Error.CutOff)) =>
              IO.pure((got.map(_.asRight) :+ cut.asLeft) ++ lines.drop(got.size + 1).map(_ => Child.Error.Deadline.asLeft))
            // a fault of its own is the case's however close the deadline is; the lines after it may be cut off
            case (got, Some(fault)) =>
              run(lines.drop(got.size + 1), stall, deadline).map(rest => (got.map(_.asRight) :+ fault.asLeft) ++ rest)
          }
      }
}

object Child {

  /** Why a line has no record, or what a runner did wrong with no line to blame. */
  enum Error {

    /** The run's deadline passed before a runner got to the line: no fault of the case. */
    case Deadline

    /**
     * The deadline stopped the runner on this line: no fault of the case. The read and the write it ended are kept as they
     * failed.
     */
    case CutOff(readFailure: Option[Throwable], writing: Writing)
    case NoRecord(termination: Termination, readFailure: Option[Throwable], writing: Writing)

    /** The output ended inside a line. Nothing says the line is whole, so it is no record, even if it reads as one. */
    case Unterminated(termination: Termination, output: Preview, writing: Writing)

    /** The runner answered every line without reading them all: it refused the rest, or left them until it was killed. */
    case InputRefused(termination: Termination, cause: Throwable)

    /** The runner, its input closed with every line answered, exited with a failure or did not exit. */
    case Shutdown(termination: Termination)

    /** Output after the last record asked for. */
    case Surplus(output: Preview)
  }

  /** Why the driver killed a runner. */
  enum Kill {
    case Stalled, Deadline
  }

  /** How reading a batch's records ended. */
  private[difffuzz] enum Reading {
    case Whole, Ended
    case Unterminated(bytes: ByteVector)
    case Malformed(cause: CharacterCodingException)
    case Failed(cause: Throwable)
  }

  /** How writing a batch's lines ended: a write that failed, before the driver stopped the runner (the runner's own refusal) or after. */
  enum Writing {
    case Whole
    case Refused(cause: Throwable)
    case Cut(cause: Throwable)
  }

  /** What a batch's end says of the runner: nothing, a fault of the run, or the reply of the first case not answered. */
  private[difffuzz] enum Verdict {
    case Answered
    case OfRun(error: Error)
    case OfCase(error: Error)
  }

  /**
   * The verdict on every way a batch ends. `kill` is the watchdog's, if it had come when the reading ended (with every line
   * answered, when the writing did), and `termination` is how the runner then was. Every failure seen, of the reading or the
   * writing, is in the verdict with its cause, whoever is to blame for it.
   *
   *   - Every line answered: a runner that had read its last line had been written it, so one that could not be written them
   *     all answered without reading, and the run fails.
   *   - A line that is no text is the runner's own, whenever it was read.
   *   - No kill: whatever ended the reading is the fault.
   *   - The stall's kill: the case took too long, which is its fault.
   *   - The deadline's kill: a write refused before it is the fault. With none, the case is cut off, which blames nobody.
   */
  private[difffuzz] def verdict(reading: Reading, writing: Writing, kill: Option[Kill], termination: Termination): Verdict = {
    val readFailure = reading match {
      case Reading.Malformed(cause)                                => Some(cause)
      case Reading.Failed(cause)                                   => Some(cause)
      case Reading.Whole | Reading.Ended | Reading.Unterminated(_) => None
    }
    (reading, kill, writing) match {
      case (Reading.Whole, _, Writing.Whole)          => Verdict.Answered
      case (Reading.Whole, _, Writing.Refused(cause)) => Verdict.OfRun(Error.InputRefused(termination, cause))
      case (Reading.Whole, _, Writing.Cut(cause))     => Verdict.OfRun(Error.InputRefused(termination, cause))
      case (Reading.Malformed(_), _, _) =>
        Verdict.OfCase(Error.NoRecord(termination, readFailure, writing))
      case (Reading.Ended | Reading.Failed(_), None | Some(Kill.Stalled), _) =>
        Verdict.OfCase(Error.NoRecord(termination, readFailure, writing))
      case (Reading.Unterminated(bytes), None | Some(Kill.Stalled), _) =>
        Verdict.OfCase(Error.Unterminated(termination, preview(bytes), writing))
      case (Reading.Ended | Reading.Unterminated(_) | Reading.Failed(_), Some(Kill.Deadline), Writing.Refused(_)) =>
        Verdict.OfCase(Error.NoRecord(termination, readFailure, writing))
      case (
            Reading.Ended | Reading.Unterminated(_) | Reading.Failed(_),
            Some(Kill.Deadline),
            Writing.Whole | Writing.Cut(_)
          ) =>
        Verdict.OfCase(Error.CutOff(readFailure, writing))
    }
  }

  /** The start of output that is no line, to name it by. */
  private def preview(b: ByteVector): Preview = Preview.of(new String(b.toArray, UTF_8))

  enum Termination {
    case Exited(code: Int)
    case Hung

    /** The driver killed it, and why. */
    case Killed(kill: Kill)
  }

  /** No deadline. */
  val Never: FiniteDuration = Long.MaxValue.nanos

  /**
   * Kills a runner and every process it started. A shell that forks its command (dash, unlike bash, does not exec the
   * last one) leaves the command holding the runner's stdout, so killing the shell alone never ends the read.
   */
  private def kill(p: Process): Unit = {
    p.descendants().forEach { h =>
      h.destroyForcibly(); ()
    }
    p.destroyForcibly()
    ()
  }

  def apply(lang: String, command: List[String], cwd: Path, log: File): Resource[IO, Child] =
    Resource.make(
      (Ref.of[IO, Option[Proc]](None), Ref.of[IO, Vector[Error]](Vector.empty)).mapN(new Child(lang, command, cwd, log, _, _))
    )(_.stop)
}
