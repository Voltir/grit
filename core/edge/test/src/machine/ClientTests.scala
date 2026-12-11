package grit.edge.machine

import java.io.IOException
import java.nio.file.attribute.PosixFilePermissions
import java.nio.file.{Files, Path}

import scala.concurrent.duration.*

import grit.core.clock.Clock
import grit.core.either.Got.got
import grit.core.host.{
  AbsPath,
  Admission,
  Admissions,
  Allocatable,
  Amount,
  Argv,
  CapacityHolder,
  CapacityName,
  CapacityStanding,
  HostError,
  InMemoryAdmissions,
  MachineName,
  NotAdmitted,
  RelPath,
  ResourceRequest,
  ResourceRequests,
  Started
}
import grit.edge.http.{Answer, Listen, Listener, Response, Status}
import grit.host.checkout.{LocalProcesses, Redaction}

import utest.*

/** [[Client.script]] run by bash 5 against a real [[MachineListener]], its beat 50 ms: an
  * admissions directory holding the client, its token and a listening entry, and a checkout whose
  * `mill` and `hold` stand in for a build.
  */
object ClientTests extends TestSuite {

  private val Token = "t0ken-for-the-machine-client-tests"
  private val build = got(CapacityName.of("build"))
  private val allocatable =
    got(Allocatable.of(got(Amount.of("4Gi", "4")), Map(build -> got(Amount.of("2Gi", "2")))))
  private val Requests = got(ResourceRequests.read("build 2Gi 2 ./mill\nbig 64Gi 8 hog\n"))
  private val SystemPath = "/usr/local/bin:/usr/bin:/bin"

  /** How a run ended: its exit code, its output's lines and its errors. */
  private final case class Done(exit: Int, out: Vector[String], err: String)

  /** An admissions directory and a checkout, under one temporary root. */
  private final case class Machine(root: Path, admissions: Path, checkout: Path) {
    def client: Path = admissions.resolve("grit")
  }

  private def inMachine[A](body: Machine => A): A = {
    val root = Files.createTempDirectory("grit-client").toRealPath()
    val admissions = Files.createDirectories(root.resolve("admissions/listening")).getParent
    val checkout = Files.createDirectories(root.resolve("repo"))
    Files.writeString(admissions.resolve("token"), Token)
    executable(admissions.resolve("grit"), Client.script)
    executable(
      checkout.resolve("mill"),
      "#!/usr/bin/env bash\necho \"ran ${GRIT_ADMITTED-} ${GRIT_ADMITTED_CPUS-}\"\n"
    )
    executable(
      checkout.resolve("hold"),
      "#!/usr/bin/env bash\necho \"$$\" > \"$ROOT/started\"\nexec sleep 30\n"
    )
    try body(Machine(root, admissions, checkout))
    finally Files.walk(root).sorted(java.util.Comparator.reverseOrder()).forEach(Files.delete)
  }

  private def executable(path: Path, text: String): Unit = {
    Files.writeString(path, text)
    val _ = Files.setPosixFilePermissions(path, PosixFilePermissions.fromString("rwx------"))
  }

  /** The checkout's requests; why not, for the directory `broken` names. */
  private def requestsAt(broken: Option[Path]): AbsPath -> Either[String, ResourceRequests] =
    dir =>
      if (broken.exists(_.toString == AbsPath.value(dir)))
        Left(s"`${AbsPath.value(dir)}/.grit/requests`, line 1: no amount")
      else Right(Requests)

  private def listening(
      m: Machine,
      admissions: Admissions^,
      broken: Option[Path] = None,
      beat: FiniteDuration = 50.millis
  ): Listener^ = {
    val l = got(
      MachineListener
        .opened(
          got(Listen.parse("127.0.0.1:0")),
          admissions,
          MachineName.Local,
          requestsAt(broken),
          identity,
          Token,
          Clock.system(),
          _ => (),
          beat
        )
        .left
        .map(_.toString)
    )
    listed(m, l)
    l
  }

  private def listed(m: Machine, l: Listener^): Unit = {
    val _ = Files.writeString(m.admissions.resolve("listening/1-1-0"), l.at.shown + "\n")
  }

  /** `script` run by bash in the checkout, with `GRIT` the client, `REPO` the checkout and
    * `ROOT` the temporary root, and no other variable but `PATH` and `HOME`.
    */
  private def bash(m: Machine, script: String): Done = {
    val vars = Vector(
      s"PATH=$SystemPath",
      s"HOME=${m.root}",
      s"GRIT=${m.client}",
      s"REPO=${m.checkout}",
      s"ROOT=${m.root}"
    )
    val argv = got(Argv.of("/usr/bin/env", (("-i" +: vars) ++ Vector("bash", "-c", script))*))
    val deadline = 4.seconds.fromNow
    val done = new LocalProcesses(m.checkout, Map("PATH" -> SystemPath), Redaction.of(Map.empty))
      .started(argv, RelPath.Root) { (s: Started^) =>
        try s.input.close()
        catch { case _: IOException => () }
        val out = Vector.newBuilder[String]
        var reading = true
        while (reading)
          s.next(deadline.timeLeft.max(1.milli)) match {
            case Started.Next.Line(text) => out += text
            case Started.Next.Ended | Started.Next.Quiet => reading = false
          }
        s.await(deadline.timeLeft.max(1.milli)).map(r => Done(r.exit, out.result(), r.output.text))
      }
    done.flatten match {
      case Right(d) => d
      case Left(HostError.TimedOut(after, output)) =>
        throw new java.lang.AssertionError(s"bash ran past $after: ${output.text}")
      case Left(other) => throw new java.lang.AssertionError(other.message)
    }
  }

  private def holders(a: Admissions^): Vector[String] =
    got(a.standing).held.flatMap(_.holder).map(_.command)

  /** Whether `a` holds nothing, waited for up to 2 s. */
  private def freed(a: Admissions^): Boolean = {
    val until = System.nanoTime() + 2.seconds.toNanos
    var met = holders(a).isEmpty
    while (!met && System.nanoTime() < until) {
      Thread.sleep(10)
      met = holders(a).isEmpty
    }
    met
  }

  private val Mill = "\"$GRIT\" machine admit --as ./mill -- \"$REPO/mill\" --ticker false compile"

  /** Admissions refusing every request as unavailable, for `why`. */
  private def unavailable(why: String): Admissions = new Admissions {
    def admit(
        r: ResourceRequest,
        h: CapacityHolder,
        w: FiniteDuration
    ): Either[NotAdmitted, Admission^] =
      Left(NotAdmitted.Unavailable(why))
    def standing: Either[String, CapacityStanding] = Left(why)
  }

  val tests = Tests {
    test(
      "admit runs the command, its words as given, with GRIT_ADMITTED_CPUS and frees the hold when it exits"
    ) {
      inMachine { m =>
        val a = new InMemoryAdmissions(allocatable)
        val l = listening(m, a)
        try {
          executable(
            m.checkout.resolve("mill"),
            "#!/usr/bin/env bash\necho \"ran $GRIT_ADMITTED $GRIT_ADMITTED_CPUS\"\n" +
              "\"$GRIT\" machine capacity | grep -c 'by `./mill --ticker false compile`'\nexit 3\n"
          )
          val done = bash(m, Mill)
          (done.exit, done.out, freed(a)) ==> (3, Vector("ran 1 2", "1"), true)
        } finally l.close()
      }
    }

    test("no listener: says so, runs unadmitted") {
      inMachine { m =>
        val l = listening(m, new InMemoryAdmissions(allocatable))
        l.close()
        val done = bash(m, Mill)
        (done.exit, done.out, done.err) ==>
          (0, Vector("ran 1 "), "grit: no grit admits builds on this machine; running unadmitted\n")
      }
    }

    test("unavailable: says why, runs unadmitted") {
      inMachine { m =>
        val l = listening(m, unavailable("`/x/admissions` is closed"))
        try {
          val done = bash(m, Mill)
          (done.exit, done.out, done.err) ==>
            (0, Vector("ran 1 "), "grit: `/x/admissions` is closed; running unadmitted\n")
        } finally l.close()
      }
    }

    test("an unreadable requests file: says so, runs unadmitted") {
      inMachine { m =>
        val l = listening(m, new InMemoryAdmissions(allocatable), broken = Some(m.checkout))
        try {
          val done = bash(m, Mill)
          (done.exit, done.out, done.err) ==> (
            0,
            Vector("ran 1 "),
            s"grit: `${m.checkout}/.grit/requests`, line 1: no amount; running unadmitted\n"
          )
        } finally l.close()
      }
    }

    test("a command in a git checkout's subdirectory is asked for at the checkout's root") {
      inMachine { m =>
        val l = listening(m, new InMemoryAdmissions(allocatable), broken = Some(m.checkout))
        try {
          val scripts = Files.createDirectories(m.checkout.resolve("scripts"))
          Files.copy(m.checkout.resolve("mill"), scripts.resolve("check"))
          val done = bash(
            m,
            "git init -q \"$REPO\" && \"$GRIT\" machine admit --as scripts/check -- \"$REPO/scripts/check\""
          )
          (done.exit, done.err) ==> (
            0,
            s"grit: `${m.checkout}/.grit/requests`, line 1: no amount; running unadmitted\n"
          )
        } finally l.close()
      }
    }

    test("a 400 from an older listener: runs unadmitted") {
      inMachine { m =>
        val l = got(
          Listener
            .open(
              got(Listen.parse("127.0.0.1:0")),
              (_, _) => Answer.Whole(Response.text(Status.BadRequest, "version 2 is not 1")),
              _ => ()
            )
            .left
            .map(_.toString)
        )
        listed(m, l)
        try {
          val done = bash(m, Mill)
          (done.exit, done.out, done.err) ==> (
            0,
            Vector("ran 1 "),
            s"grit: the listener at ${l.at.shown} answered `version 2 is not 1`; running unadmitted\n"
          )
        } finally l.close()
      }
    }

    test("a listener that stops answering before admitting: says so, runs unadmitted") {
      inMachine { m =>
        val l = got(
          Listener
            .open(
              got(Listen.parse("127.0.0.1:0")),
              (_, _) =>
                Answer.Held(_ =>
                  try Thread.sleep(10000)
                  catch { case _: InterruptedException => () }
                ),
              _ => ()
            )
            .left
            .map(_.toString)
        )
        listed(m, l)
        try {
          val done = bash(m, s"GRIT_ADMIT_SILENCE=0.5 $Mill")
          (done.exit, done.out, done.err) ==> (
            0,
            Vector("ran 1 "),
            s"grit: the listener at ${l.at.shown} stopped answering; running unadmitted\n"
          )
        } finally l.close()
      }
    }

    test("refused exits 75 with the reason, naming the escape") {
      inMachine { m =>
        val why = NotAdmitted.ResourceLimit(
          ResourceRequest(build, got(Amount.of("2Gi", "2"))),
          Admissions.Within,
          CapacityStanding(allocatable, Vector.empty, Vector.empty).totals
        )
        val refusing = new Admissions {
          def admit(
              r: ResourceRequest,
              h: CapacityHolder,
              w: FiniteDuration
          ): Either[NotAdmitted, Admission^] = Left(why)
          def standing: Either[String, CapacityStanding] = Left("not asked")
        }
        val l = listening(m, refusing)
        try {
          val done = bash(m, "\"$GRIT\" machine admit --as ./mill -- \"$REPO/mill\"")
          (done.exit, done.out, done.err) ==> (
            75,
            Vector.empty,
            s"grit: ${why.message} GRIT_ADMITTED=1 before the command runs it unadmitted.\n"
          )
        } finally l.close()
      }
    }

    test("waiting: says so once, naming the escape, and runs the command once admitted") {
      inMachine { m =>
        val l = listening(m, new InMemoryAdmissions(allocatable))
        try {
          val done = bash(
            m,
            """"$GRIT" machine admit --as ./mill -- "$REPO/hold" > /dev/null 2>&1 &
              |for _ in $(seq 60); do [[ -s "$ROOT/started" ]] && break; sleep 0.05; done
              |( sleep 0.4; kill "$(cat "$ROOT/started")" ) &
              |"$GRIT" machine admit --as ./mill -- "$REPO/mill"
              |wait
              |""".stripMargin
          )
          val said = done.err.linesIterator.toVector
          (
            done.out,
            said.size,
            said.forall(_.startsWith("grit: Waiting ")),
            said.forall(_.endsWith(" (GRIT_ADMITTED=1 before the command runs it now, unadmitted)"))
          ) ==> (Vector("ran 1 2"), 1, true, true)
        } finally l.close()
      }
    }

    test("an admitted command reads the client's own stdin") {
      inMachine { m =>
        val l = listening(m, new InMemoryAdmissions(allocatable))
        try {
          executable(m.checkout.resolve("mill"), "#!/usr/bin/env bash\ncat\n")
          bash(m, "printf 'one\\ntwo\\n' | " + Mill).out ==> Vector("one", "two")
        } finally l.close()
      }
    }

    test("once the command ends, its connection's curl has ended too") {
      inMachine { m =>
        // A beat long enough that a curl left running would still be alive to be seen.
        val l = listening(m, new InMemoryAdmissions(allocatable), beat = 2.seconds)
        try {
          bash(
            m,
            // `[:]`, so the pattern does not match this script's own command line.
            s"$Mill; pgrep -fc '[:]${l.at.port}/command/machine_admit' || true"
          ).out ==> Vector("ran 1 2", "0")
        } finally l.close()
      }
    }

    test("a TERM to the client reaches the admitted command, whose status it exits with") {
      inMachine { m =>
        val l = listening(m, new InMemoryAdmissions(allocatable))
        try {
          executable(
            m.checkout.resolve("term"),
            "#!/usr/bin/env bash\n" +
              "trap 'echo got-term > \"$ROOT/term\"; kill %1; exit 143' TERM\n" +
              "echo \"$$\" > \"$ROOT/started\"\nsleep 30 &\nwait\n"
          )
          bash(
            m,
            """"$GRIT" machine admit --as ./mill -- "$REPO/term" &
              |client=$!
              |for _ in $(seq 60); do [[ -s "$ROOT/started" ]] && break; sleep 0.05; done
              |kill -TERM "$client"
              |wait "$client"; echo "exit $?"
              |cat "$ROOT/term" 2>/dev/null || echo "no term"
              |kill "$(cat "$ROOT/started")" 2>/dev/null || true
              |""".stripMargin
          ).out ==> Vector("exit 143", "got-term")
        } finally l.close()
      }
    }

    test("killed -9, its hold is freed") {
      inMachine { m =>
        val a = new InMemoryAdmissions(allocatable)
        val l = listening(m, a)
        try {
          val done = bash(
            m,
            """"$GRIT" machine admit --as ./mill -- "$REPO/hold" > /dev/null 2>&1 &
              |client=$!
              |for _ in $(seq 60); do [[ -s "$ROOT/started" ]] && break; sleep 0.05; done
              |"$GRIT" machine capacity | grep -c 'by `./mill`'
              |kill -9 "$client"
              |sleep 0.5
              |"$GRIT" machine capacity | grep -c 'by `./mill`'
              |kill "$(cat "$ROOT/started")"
              |""".stripMargin
          )
          done.out ==> Vector("1", "0")
        } finally l.close()
      }
    }

    test("shellcheck finds nothing in the client") {
      val shellcheck = sys.env
        .get("GRIT_SHELLCHECK")
        .filter(p => Files.isExecutable(Path.of(p)))
        .getOrElse(
          throw new java.lang.AssertionError(
            "no tools/shellcheck: run bash scripts/fetch-shellcheck.sh"
          )
        )
      inMachine { m =>
        val done = bash(m, s"exec '$shellcheck' --norc -f gcc \"$$GRIT\"")
        (done.exit, done.out) ==> (0, Vector.empty)
      }
    }
  }
}
