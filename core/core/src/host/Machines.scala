package grit.core.host

import grit.core.place.{Place, Repository}

/** Which machine runs each conversation's workflows: the machine holding the repository its room
  * is or lies within (a run of work's, or a child's spawned within it), else the engine's; and how
  * many runs each machine other than the engine's takes at once.
  */
final case class Machines private (
    engine: MachineName,
    holding: Map[Repository, MachineName],
    runs: Map[MachineName, Int]
) extends caps.Pure {

  /** The machine the workflows of a conversation whose room is `room` run on. */
  def of(room: Place): MachineName =
    room.repository.flatMap(holding.get).getOrElse(engine)

  /** Every machine named: the engine's, each holding a repository and each with a run limit. */
  def all: Set[MachineName] = holding.values.toSet ++ runs.keySet + engine
}

object Machines {

  /** Everything on `engine`. */
  def on(engine: MachineName): Machines = Machines(engine, Map.empty, Map.empty)

  /** These, or why not: a repository held on two machines; a machine other than `engine` holding
    * a repository with no run limit, or a limit below 1; a limit for `engine`.
    *
    * @param runs
    *   how many runs each machine other than the engine's takes at once; naming one declares it,
    *   holding a repository or not. A machine with no executor running gets a queue registered
    *   that nothing listens to.
    */
  def of(
      engine: MachineName,
      holding: Vector[(Repository, MachineName)],
      runs: Map[MachineName, Int]
  ): Either[String, Machines] = {
    val held = holding.groupMap(_._1)(_._2).view.mapValues(_.distinct).toMap
    val elsewhere = holding.map(_._2).filter(_ != engine).distinct
    val named = (m: MachineName) => MachineName.value(m)
    for {
      _ <- held.toVector
        .sortBy(_._1.name)
        .collectFirst { case (r, Vector(a, b, _*)) =>
          s"the repository ${r.name} is held on two machines, ${named(a)} and ${named(b)}"
        }
        .toLeft(())
      _ <- elsewhere
        .find(!runs.contains(_))
        .map(m => s"the machine ${named(m)} holds a repository and has no run limit")
        .toLeft(())
      _ <- runs.toVector
        .sortBy((m, _) => named(m))
        .collectFirst {
          case (m, _) if m == engine =>
            s"the engine's machine ${named(m)} takes no run limit: its queue has none"
          case (m, n) if n < 1 => s"the machine ${named(m)}'s run limit, $n, is below 1"
        }
        .toLeft(())
      // No repository is held twice past here, so a repeat names the machine it named before.
    } yield Machines(engine, holding.toMap, runs)
  }
}
