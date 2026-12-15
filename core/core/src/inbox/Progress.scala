package grit.core.inbox

import grit.core.act.FailureKind
import grit.core.message.Message

/** Where a turn has got to, as an edge reads it through the [[Inbox]]. */
enum Progress {

  /** Not yet run to its end: never started, queued, or running. */
  case Open

  /** Run to its end: its reply (the entry [[grit.core.id.TurnRef.replyId]] names), or `None`
    * when it ended with none, and the turn's outcome as its workflow returned it, or why it
    * returned none.
    */
  case Done(reply: Option[Message.Assistant], outcome: String)

  /** How the turn ended, as a `Done`'s outcome says; [[TurnEnding.Otherwise]] while `Open`. */
  def ending: TurnEnding = this match {
    case Done(_, outcome) => TurnEnding.of(outcome)
    case Open => TurnEnding.Otherwise
  }
}

/** How a turn ended, as its workflow's outcome says it ([[Progress.Done.ending]]): the whole
  * turn's ending, where the turn's `TurnLoop.Ended` is how one round's reply ended it, and a
  * failure such as running out of output is [[Failed]] of its kind.
  */
enum TurnEnding {

  /** It ended on its last calls, its requests having reached their limit (ADR 0052) or its
    * calls run out, and its model did not declare its task done (ADR 0058): its task goes on in
    * a new turn only when its driver continues it ([[Inbox.continued]]).
    */
  case AtLimit

  /** It ended with a reply and no request to go on: before its last call (on a turn briefed
    * for one task, before its last call with tools), or declaring its task done on them. Its
    * driver may check its task (ADR 0058).
    */
  case Answered

  /** It failed, as `kind`. */
  case Failed(kind: FailureKind)

  /** Any other way: it drafted or posted its answer, or failed as an outcome naming no kind
    * says.
    */
  case Otherwise
}

object TurnEnding {

  /** What the outcome of a turn that ended with a reply begins with, before `": "`. */
  val Replied: String = "replied"

  /** What the outcome of a turn that ended at its limit ends with. */
  val AtLimitSaid: String = "; ended at its limit"

  /** What the outcome of a turn that failed begins with: `failed: `. */
  val FailedSaid: String = "failed: "

  /** Every ending. */
  val all: Vector[TurnEnding] =
    Vector(Answered, AtLimit, Otherwise) ++ FailureKind.values.toVector.map(Failed(_))

  /** How the outcome `outcome` says its turn ended: [[AtLimit]] when it ends with
    * [[AtLimitSaid]], [[Answered]] when it begins with [[Replied]], [[Failed]] when it begins
    * with [[FailedSaid]] and a kind's [[FailureKind.word]] before `:`, else [[Otherwise]].
    */
  def of(outcome: String): TurnEnding =
    if (outcome.endsWith(AtLimitSaid)) AtLimit
    else if (outcome.startsWith(Replied + ": ")) Answered
    else if (outcome.startsWith(FailedSaid))
      FailureKind
        .read(outcome.stripPrefix(FailedSaid).takeWhile(_ != ':'))
        .fold(Otherwise)(Failed(_))
    else Otherwise

  /** `ending` as a ring and a spawn's records write it: `answered`, `atLimit`, `otherwise`, or
    * `failed:` and its kind's [[FailureKind.word]]; one token each.
    */
  def word(ending: TurnEnding): String = ending match {
    case Answered => "answered"
    case AtLimit => "atLimit"
    case Otherwise => "otherwise"
    case Failed(kind) => s"failed:${FailureKind.word(kind)}"
  }

  /** The ending [[word]] writes as `text`; `None` for any other text. */
  def read(text: String): Option[TurnEnding] = all.find(word(_) == text)
}
