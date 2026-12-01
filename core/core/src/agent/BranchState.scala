package grit.core.agent

import grit.core.place.WorkName
import grit.core.store.{Acceptance, CheckoutState, PayloadJson}

/** What a coding run's branch held once a turn of it ended, read by grit in the run's copy
  * (the `branch_state` call), never told by its model, once what the copy left uncommitted was
  * committed to the branch: how it differs from origin's default
  * branch, `None` when git could not read it, and its acceptance check's verdict, `None` when
  * its run names no check.
  */
final case class BranchState(
    run: WorkName,
    diff: Option[CheckoutState.Diff],
    accepted: Option[Acceptance]
) extends caps.Pure {

  def branch: String = WorkName.branch(run)
}

object BranchState {

  /** 10 KB: the most its JSON holds, the sum of its parts' bounds: a diff's base, stat and
    * untracked names ([[CheckoutState.BaseBytes]], [[CheckoutState.StatBytes]],
    * [[CheckoutState.UntrackedBytes]]), and a failed check's command and tail
    * ([[WentOn.CommandBytes]], [[WentOn.TailBytes]]) or why it went unrun
    * ([[Acceptance.WhyChars]]), with room for the run's name and the keys.
    */
  val MostBytes: Int = 10 * 1024

  /** `{"run":r}`, with `"diff"` and `"accepted"` when read ([[PayloadJson.writeDiff]],
    * [[PayloadJson.writeAcceptance]]).
    */
  def json(b: BranchState): ujson.Value = {
    val o = ujson.Obj("run" -> WorkName.value(b.run))
    b.diff.foreach(d => o("diff") = PayloadJson.writeDiff(d))
    b.accepted.foreach(a => o("accepted") = PayloadJson.writeAcceptance(a))
    o
  }

  /** [[json]]'s form read back, or why it is none. */
  def read(v: ujson.Value): Either[String, BranchState] =
    v match {
      case o: ujson.Obj =>
        for {
          run <- o.value.get("run") match {
            case Some(ujson.Str(r)) => WorkName.of(r)
            case _ => Left("a branch state names no run")
          }
          diff <- o.value.get("diff").fold(Right(None))(PayloadJson.readDiff(_).map(Some(_)))
          accepted <- o.value
            .get("accepted")
            .fold(Right(None))(PayloadJson.readAcceptance(_).map(Some(_)))
        } yield BranchState(run, diff, accepted)
      case _ => Left("a branch state is not an object")
    }
}
