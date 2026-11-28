package grit.dbos.engine

import grit.core.clock.Clock
import grit.core.durable.Durable
import grit.core.id.WorkflowId
import grit.core.visibility.Visibility
import grit.dbos.sql.DbConfig

/** A laptop's process: [[LiveEngine.Laptop]]'s executor on the database `GRIT_DATABASE_*`
  * names, as grit `test` at [[LiveEngine.Clean]] under [[LiveEngine.Pinned]], running each
  * turn as one step, `work`, until it is killed or its executor stops, then exiting with the
  * code of why it stopped. With `--halt-in-step` it halts the JVM with [[Halted]] inside that
  * step; with `--block-in-step` the step waits until interrupted.
  */
object MachineChild {

  /** The exit code of a halt inside the step. */
  val Halted = 37

  /** The exit code when the executor would not open. */
  val Refused = 3

  /** The exit code after a stop by [[StoppedBy.LockLost]]. */
  val LockLost = 41

  /** The exit code after a stop by [[StoppedBy.NewEngine]]. */
  val NewEngine = 42

  def main(args: Array[String]): Unit = {
    val config = DbConfig.fromEnv(sys.env).fold(e => sys.error(e.message), identity)
    val halt = args.contains("--halt-in-step")
    val block = args.contains("--block-in-step")
    val clock: Clock^ = Clock.system()
    val executor = opened(config, clock, 60)
    val nothing = (id: WorkflowId) => (_: Durable^) ?=> WorkflowId.value(id)
    executor.launch(
      id =>
        d ?=>
          d.step("work") { () =>
            if (halt) java.lang.Runtime.getRuntime.halt(Halted)
            if (block)
              try { Thread.sleep(600000); "slept" }
              catch { case _: InterruptedException => "interrupted" }
            else WorkflowId.value(id)
          },
      nothing,
      nothing,
      nothing,
      nothing,
      LiveEngine.Unplaced,
      Vector.empty
    )
    while (executor.stoppedBy.isEmpty) Thread.sleep(100)
    executor.close()
    sys.exit(executor.stoppedBy match {
      case Some(StoppedBy.LockLost) => LockLost
      case Some(StoppedBy.NewEngine) => NewEngine
      case _ => 0
    })
  }

  /** The executor, trying `tries` times, half a second apart, while a halted process's lock is
    * still held; exits with [[Refused]] on any other refusal, or after the last try.
    */
  private def opened(config: DbConfig, clock: Clock^, tries: Int): Executor^ =
    Executor.open(
      config,
      LiveEngine.Laptop,
      "test",
      LiveEngine.Identity,
      LiveEngine.Uncapped,
      Visibility.Shipped,
      LiveEngine.Pinned,
      clock,
      LiveEngine.Clean
    ) match {
      case Right(executor) => executor
      case Left(ExecutorRefused.Lock(_)) if tries > 1 =>
        Thread.sleep(500)
        opened(config, clock, tries - 1)
      case Left(refused) =>
        System.err.println(refused.message(clock.now()))
        sys.exit(Refused)
    }
}
