package grit.core.agent

import grit.core.place.{BranchPrefix, WorkName}
import grit.core.store.{Acceptance, CheckoutState, PayloadJson}

/** What a coding run's branch held once a turn of it ended, read by grit in the run's copy
  * (the `branch_state` call), never told by its model, once what the copy left uncommitted was
  * committed to the branch: how it differs from origin's default
  * branch, `None` when git could not read it, and its acceptance check's verdict, `None` when
  * its run names no check. `prefix`: what its clone's run branches sit under, as the host that
  * read it declares, so its branch is `{prefix}/{run}`.
  */
final case class BranchState(
    run: WorkName,
    prefix: BranchPrefix,
    diff: Option[CheckoutState.Diff],
    accepted: Option[Acceptance]
) extends caps.Pure {

  def branch: String = BranchPrefix.branch(prefix, run)
}

object BranchState {

  /** 10 KB: the most its JSON holds, the sum of its parts' bounds: a diff's base, stat and
    * untracked names ([[CheckoutState.BaseBytes]], [[CheckoutState.StatBytes]],
    * [[CheckoutState.UntrackedBytes]]), and a failed check's command and tail
    * ([[WentOn.CommandBytes]], [[WentOn.TailBytes]]) or why it went unrun
    * ([[Acceptance.WhyChars]]), with room for the run's name, its prefix and the keys.
    */
  val MostBytes: Int = 10 * 1024

  /** `{"run":r,"prefix":p}`, with `"diff"` and `"accepted"` when read
    * ([[PayloadJson.writeDiff]], [[PayloadJson.writeAcceptance]]).
    */
  def json(b: BranchState): ujson.Value = {
    val o = ujson.Obj("run" -> WorkName.value(b.run), "prefix" -> BranchPrefix.value(b.prefix))
    b.diff.foreach(d => o("diff") = PayloadJson.writeDiff(d))
    b.accepted.foreach(a => o("accepted") = PayloadJson.writeAcceptance(a))
    o
  }

  /** [[json]]'s form read back, or why it is none; one with no `"prefix"`, written before grit
    * recorded it, is under [[BranchPrefix.Grit]].
    */
  def read(v: ujson.Value): Either[String, BranchState] =
    v match {
      case o: ujson.Obj =>
        for {
          run <- o.value.get("run") match {
            case Some(ujson.Str(r)) => WorkName.of(r)
            case _ => Left("a branch state names no run")
          }
          prefix <- o.value.get("prefix") match {
            case None => Right(BranchPrefix.Grit)
            case Some(ujson.Str(p)) => BranchPrefix.of(p)
            case Some(_) => Left("a branch state's prefix is not a string")
          }
          diff <- o.value.get("diff").fold(Right(None))(PayloadJson.readDiff(_).map(Some(_)))
          accepted <- o.value
            .get("accepted")
            .fold(Right(None))(PayloadJson.readAcceptance(_).map(Some(_)))
        } yield BranchState(run, prefix, diff, accepted)
      case _ => Left("a branch state is not an object")
    }
}
