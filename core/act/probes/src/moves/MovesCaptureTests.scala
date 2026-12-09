package grit.act.moves

import grit.core.durable.Probes
import grit.core.durable.Probes.classpath

import utest.*

/** What capture checking rejects about [[DurableMoves]] (ADR 0068): what a run's body returns,
  * through `plain` or `keeping`, cannot carry its moves out, and the body makes no step of its
  * own beside them, so the run's next step may use the program's `Steps` they were made
  * through. A judgment's writing pose reads its reply purely, so it cannot ask a model again
  * uncharged ([[Judging.Pose.writing]]). Pinned by compiling probe sources against act with
  * act's own flags; `assertCompileError` cannot see capture errors (docs/capture-checking.md).
  */
object MovesCaptureTests extends TestSuite {

  private val prelude =
    """package probe
      |import grit.act.moves.*
      |import grit.core.act.*
      |import grit.core.document.DocumentKeeper
      |import grit.core.files.PieceKeeper
      |import grit.core.durable.{Flow, Step, StepName, Steps}
      |final case class Reply(text: String) extends caps.Pure
      |val peek: Flow[KeepingEnv, Unit, Nothing, String] =
      |  Flow.step(Step[KeepingEnv, Unit, String](StepName("peek"))(r => _ => "x"))
      |""".stripMargin

  /** `body` as a run's: over an acting, its limits and keepers, in a keeping program's steps. */
  private def run(body: String): String =
    "def run(acting: Acting, limits: MoveLimits, plugin: grit.core.id.PluginName, keeper: DocumentKeeper, pieces: PieceKeeper)" +
      s"(using steps: Steps[KeepingEnv]^): Reply = {\n$body\n}"

  /** The error messages from compiling `body` as a run's, with every probe below. */
  private def errors(body: String): List[String] = compiled.errors(run(body))

  private val bound = "does not conform to upper bound scala.caps.Pure"

  private val runs =
    """val plain = DurableMoves.plain[Reply](acting, limits)(moves => Reply(moves.toString))
      |val kept = DurableMoves.keeping(acting, limits, plugin, keeper, pieces, _ => true)(moves => Reply(moves.toString))
      |Reply(steps.run(peek, ()).merge + plain.text + kept.text)""".stripMargin

  private val plainReturnsMoves =
    """val _ = DurableMoves.plain[Moves^](acting, limits)(moves => moves)
      |Reply("")""".stripMargin

  private val keepingReturnsMoves =
    """val _ = DurableMoves.keeping[Keeping^](acting, limits, plugin, keeper, pieces, _ => true)(moves => moves)
      |Reply("")""".stripMargin

  private val plainSteps =
    """DurableMoves.plain[Reply](acting, limits)(moves => {
      |  val seen = steps.run(peek, ()).merge
      |  Reply(moves.toString + seen)
      |})""".stripMargin

  private val keepingSteps =
    """DurableMoves.keeping(acting, limits, plugin, keeper, pieces, _ => true)(moves => {
      |  val seen = steps.run(peek, ()).merge
      |  Reply(moves.toString + seen)
      |})""".stripMargin

  /** A turn's moves environment reaching for the start of an occasion's turn: a plain type
    * error, so that only a keeping job's environment ([[KeepingEnv.occasions]]) can start one.
    */
  private val turnStarts =
    """def start(env: MovesEnv^, turn: grit.core.id.TurnRef): Either[String, Unit] =
      |  env.occasions.unprompted.start(turn)""".stripMargin

  /** A turn's moves environment reaching for the inbox a run of work is started through: a plain
    * type error, so that only a job's environment ([[KeepingEnv.spawning]]) can start one.
    */
  private val turnSpawns =
    """def start(env: MovesEnv^): String =
      |  env.spawning.spawns.toString""".stripMargin

  /** A judgment's writing pose over `models`, its reply read by `read`. */
  private def writing(read: String): String =
    "def pose(models: grit.core.provider.Models^, routed: grit.core.route.Routed, " +
      "pins: grit.core.model.Pins, request: grit.core.provider.ModelRequest)" +
      ": Judging.Pose[String]^{models} =\n" +
      s"  Judging.Pose.writing(models, routed, pins, request)($read)"

  private val writingPure = writing("reply => reply.fold(identity, _.toString)")

  private val writingAsksAgain =
    writing("reply => models.catalog().fold(identity, _.toString) + reply.toString")

  /* A missing member stops the first compile in the typer, the bounds' refusals the second, so
   * a third answers the rest. */
  private lazy val compiled = Probes.batch(
    prelude,
    List(runs, plainReturnsMoves, keepingReturnsMoves, plainSteps, keepingSteps).map(run) ++
      List(writingPure, writingAsksAgain, turnStarts, turnSpawns)
  )

  val tests = Tests {
    test("three compiles answer every probe: a missing member's, the bounds', then the rest") {
      compiled.runs ==> 3
    }

    test("a run's body, plain or keeping, then the run's next step, compiles") {
      val errs = errors(runs)
      assert(classpath.nonEmpty, errs.isEmpty)
    }

    test("a plain run's body that returns its moves is rejected by its bound") {
      val errs = errors(plainReturnsMoves)
      assert(errs.contains(s"Type argument grit.core.act.Moves^ $bound"))
    }

    test("a keeping run's body that returns its moves is rejected by its bound") {
      val errs = errors(keepingReturnsMoves)
      assert(errs.contains(s"Type argument grit.core.act.Keeping^ $bound"))
    }

    test("a plain run's body that makes a step while its moves are live is rejected") {
      val errs = errors(plainSteps)
      assert(errs.exists(_.startsWith("Separation failure")))
    }

    test("a keeping run's body that makes a step while its moves are live is rejected") {
      val errs = errors(keepingSteps)
      assert(errs.exists(_.startsWith("Separation failure")))
    }

    test("a turn's MovesEnv holds no starter") {
      val errs = compiled.errors(turnStarts)
      assert(errs.exists(_.contains("value occasions is not a member of grit.act.moves.MovesEnv")))
    }

    test("a turn's MovesEnv holds no inbox a run of work starts through") {
      val errs = compiled.errors(turnSpawns)
      assert(errs.exists(_.contains("value spawning is not a member of grit.act.moves.MovesEnv")))
    }

    test("a writing pose whose read is pure compiles") {
      val errs = compiled.errors(writingPure)
      assert(classpath.nonEmpty, errs.isEmpty)
    }

    test("a writing pose whose read captures its models is rejected") {
      val errs = compiled.errors(writingAsksAgain)
      assert(errs.exists(e => e.contains("->{models} String") && Probes.flowsInto("{}")(List(e))))
    }
  }
}
