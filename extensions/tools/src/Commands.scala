package grit.tools

import grit.core.host.Argv

/** The commands one `run` call starts, in order: at most [[Commands.Most]], a `git commit`
  * only as the last.
  */
final case class Commands private (first: Argv, rest: Vector[Argv]) extends caps.Pure {

  /** Every command, the first then those after it, in order. */
  def all: Vector[Argv] = first +: rest

  /** The last command, whose outcome is the call's. */
  def last: Argv = rest.lastOption.getOrElse(first)
}

object Commands {

  /** 5: the first and 4 after it, within [[grit.core.host.Runs.MostEnded]]'s 8, so each
    * command's output file outlives the call.
    */
  val Most = 5

  /** `first` and `rest` as one call's commands; `Left` why not: more than [[Most]], or a
    * `git commit` before the last.
    */
  def of(first: Argv, rest: Vector[Argv]): Either[String, Commands] =
    if (rest.size > Most - 1)
      Left(s"`then` lists at most ${Most - 1} commands after this one, not ${rest.size}.")
    else {
      val all = first +: rest
      all
        .zip(all.drop(1))
        .collectFirst { case (before, after) if commits(before) => (before, after) } match {
        case Some((before, after)) =>
          Left(
            s"`git commit` may only be the last command, and `${before.written}` comes before " +
              s"`${after.written}`."
          )
        case None => Right(new Commands(first, rest))
      }
    }

  /** `argv` runs `git commit`, with any `-C <dir>` before it. */
  private[tools] def commits(argv: Argv): Boolean =
    argv.program == "git" && (argv.args match {
      case "commit" :: _ => true
      case "-C" :: _ :: "commit" :: _ => true
      case _ => false
    })
}
