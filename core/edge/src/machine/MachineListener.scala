package grit.edge.machine

import java.nio.charset.StandardCharsets.UTF_8
import java.security.MessageDigest
import java.util.concurrent.atomic.AtomicBoolean
import java.util.concurrent.{CountDownLatch, TimeUnit}

import scala.concurrent.duration.*

import grit.core.clock.Clock
import grit.core.edge.EdgeRefusal
import grit.core.host.{
  AbsPath,
  Admissions,
  Argv,
  CapacityHolder,
  MachineName,
  NotAdmitted,
  ResourceRequest,
  ResourceRequests
}
import grit.core.place.Directory
import grit.edge.http.{Answer, Challenge, Lines, Listen, Listener, Response, Status, Verb}

/** The machine's capacity admitted to builds started outside grit, over loopback HTTP, every
  * request bearing `Authorization: Bearer <token>` (401 otherwise):
  *
  *   - `POST /command/machine_admit`, a body `{"v": 1, "dir": "<absolute checkout root>",
  *     "argv": ["<program>", "<arg>", …]}` (400 for any other `v` or shape), held open and
  *     answered a line at a time: `unrequested` when no line of `dir`'s requests begins `argv`;
  *     `unavailable <why>` when they or the capacity cannot be read; `refused <why>`
  *     when it is not admitted to its capacity in time; else `waiting <totals>` each
  *     [[Beat]] while it waits, then `admitted <cores>` ([[Admission.cores]]), then `beat` each [[Beat]].
  *     Its share is held, for `argv` redacted by `redact` at `dir` on `machine`, until a line
  *     cannot be sent (the client has gone) or the listener closes.
  *   - `GET /command/machine_capacity`: the standing, naming this deployment's holders, every
  *     other as "another run"; 503 with why when it cannot be read.
  */
object MachineListener {

  /** 2 seconds: a client gone is learned of, and its hold freed, within two of them. */
  val Beat: FiniteDuration = 2.seconds

  /** Listens at `at`, refused when it is not loopback, or as [[Listener.open]] refuses. */
  def open(
      at: Listen,
      admissions: Admissions^,
      machine: MachineName,
      requestsAt: AbsPath => Either[String, ResourceRequests],
      redact: String => String,
      token: String,
      clock: Clock^,
      log: String => Unit
  ): Either[EdgeRefusal, Listener^{admissions, requestsAt, redact, clock, log}] =
    opened(at, admissions, machine, requestsAt, redact, token, clock, log, Beat)

  private[machine] def opened(
      at: Listen,
      admissions: Admissions^,
      machine: MachineName,
      requestsAt: AbsPath => Either[String, ResourceRequests],
      redact: String => String,
      token: String,
      clock: Clock^,
      log: String => Unit,
      beat: FiniteDuration
  ): Either[EdgeRefusal, Listener^{admissions, requestsAt, redact, clock, log}] =
    if (!at.loopback)
      Left(EdgeRefusal.Refused(s"${at.shown} is not loopback: this machine's capacity is its own"))
    else
      Listener.open(
        at,
        (request, _) =>
          request.bearer match {
            case None => Answer.Whole(Challenge.Asked.refused)
            case Some(sent) if !same(sent, token) => Answer.Whole(Challenge.Refused.refused)
            case Some(_) =>
              (request.verb, request.path) match {
                case (Verb.Post, Vector("command", "machine_admit")) =>
                  asked(request.body, machine, redact) match {
                    case Left(why) => Answer.Whole(Response.text(Status.BadRequest, why))
                    case Right(asked) =>
                      Answer
                        .Held(lines => admitting(asked, admissions, requestsAt, clock, beat, lines))
                  }
                case (Verb.Get, Vector("command", "machine_capacity")) =>
                  Answer.Whole(admissions.standing match {
                    case Right(s) => Response.text(Status.Ok, s.seen.written(clock.now()))
                    case Left(why) => Response.text(Status.Unavailable, why)
                  })
                case (_, Vector("command", "machine_admit")) =>
                  Answer.Whole(Response.text(Status.NotAllowed(Vector(Verb.Post)), ""))
                case (_, Vector("command", "machine_capacity")) =>
                  Answer.Whole(Response.text(Status.NotAllowed(Vector(Verb.Get)), ""))
                case _ => Answer.Whole(Response.text(Status.NotFound, ""))
              }
          },
        log
      )

  /** What a `machine_admit` body asks: the checkout, the command, and who holds its share. */
  private final case class Asked(dir: AbsPath, argv: Argv, holder: CapacityHolder)

  private def asked(
      body: String,
      machine: MachineName,
      redact: String => String
  ): Either[String, Asked] =
    for {
      json <- scala.util.Try(ujson.read(body)).toOption.toRight("the body is not JSON")
      fields <- json.objOpt.toRight("the body is not a JSON object")
      _ <- fields.get("v").flatMap(_.numOpt) match {
        case Some(1) => Right(())
        case other => Left(s"version ${other.fold("absent")(_.toString)} is not 1")
      }
      text <- fields.get("dir").flatMap(_.strOpt).toRight("`dir` is not a string")
      dir <- AbsPath.of(text)
      directory <- Directory.of(AbsPath.value(dir))
      words <- fields
        .get("argv")
        .flatMap(_.arrOpt)
        .flatMap(a => Option.when(a.forall(_.strOpt.isDefined))(a.flatMap(_.strOpt).toList))
        .toRight("`argv` is not an array of strings")
      argv <- words match {
        case program :: args => Argv.of(program, args*)
        case Nil => Left("`argv` is empty")
      }
    } yield Asked(
      dir,
      argv,
      CapacityHolder.of(redact(argv.written), MachineName.place(machine, directory))
    )

  /** `asked` answered on `lines`, its share held while they can be sent. */
  private def admitting(
      asked: Asked,
      admissions: Admissions^,
      requestsAt: AbsPath => Either[String, ResourceRequests],
      clock: Clock^,
      beat: FiniteDuration,
      lines: Lines^
  ): Unit =
    requestsAt(asked.dir).map(_.requestOf(asked.argv)) match {
      case Left(why) => val _ = lines.send(s"unavailable $why")
      case Right(None) => val _ = lines.send("unrequested")
      case Right(Some(request)) =>
        held(request, asked.holder, admissions, clock, beat, lines) match {
          case Left(NotAdmitted.Unavailable(why)) => val _ = lines.send(s"unavailable $why")
          case Left(why) => val _ = lines.send(s"refused ${why.message}")
          case Right(()) => ()
        }
    }

  /** `request` admitted to its capacity, `waiting` lines sent each `beat` while it waits from a
    * thread of their own, which interrupts this one once a line cannot be sent; then held,
    * `beat` lines sent, until one cannot be or this thread is interrupted.
    */
  private def held(
      request: ResourceRequest,
      holder: CapacityHolder,
      admissions: Admissions^,
      clock: Clock^,
      beat: FiniteDuration,
      lines: Lines^
  ): Either[NotAdmitted, Unit] = {
    val asking = Thread.currentThread()
    val started = clock.millis()
    val entered = new CountDownLatch(1)
    // Sends are made under `sending`, and none of `waiting` once `in` is set, so no `waiting`
    // line follows `admitted`, and the asking thread is interrupted only while it waits.
    val sending = new Object
    val in = new AtomicBoolean(false)
    val waiting = Thread.ofVirtual().start { () =>
      var going = true
      while (going) {
        going = !entered.await(beat.toMillis, TimeUnit.MILLISECONDS) && sending.synchronized {
          !in.get && {
            val text = admissions.standing.fold(
              why => s"Queued for admission; the capacity could not be read: $why",
              _.totals.queued(request, (clock.millis() - started).millis)
            )
            // A send that throws counts as a client gone, so the asking thread still stops.
            val sent =
              try lines.send(s"waiting $text")
              catch { case scala.util.control.NonFatal(_) => false }
            sent || { asking.interrupt(); false }
          }
        }
      }
    }
    try
      admissions.admitted(request, holder, Admissions.Within) { admission =>
        sending.synchronized(in.set(true))
        entered.countDown()
        var going = lines.send(s"admitted ${admission.cores}")
        while (going) {
          going =
            try { clock.sleep(beat); lines.send("beat") }
            catch { case _: InterruptedException => false }
        }
      }
    finally {
      entered.countDown()
      // `waiting` ends within one check once `entered` is counted down; an interrupt meanwhile
      // is kept for the caller.
      var interrupted = false
      while (waiting.isAlive)
        try waiting.join()
        catch { case _: InterruptedException => interrupted = true }
      if (interrupted) Thread.currentThread().interrupt()
    }
  }

  /** Whether `sent` is `token`, compared in time independent of where they differ. */
  private def same(sent: String, token: String): Boolean =
    MessageDigest.isEqual(sent.getBytes(UTF_8), token.getBytes(UTF_8))
}
