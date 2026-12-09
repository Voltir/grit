package grit.core.act

/** How many moves of each limited kind one run may make; a move past its kind's count is
  * refused ([[MoveError.OverLimit]]) and not made. `asks` counts asks a model answers (a JSON
  * ask's repairs within it); `judgments`, judgments ([[Posed.Judgment]]); `calls`, calls;
  * `occasions`, the rooms a run may name occasions in, one each ([[Keeping.occasion]]); `laters`,
  * the runs it may book ([[Keeping.later]]); `delegates`, the runs of work it may start
  * ([[Moves.delegate]]), a run found by its name counted as one started. Keeps are not limited:
  * they spend nothing.
  */
final case class MoveLimits private (
    asks: Int,
    calls: Int,
    judgments: Int,
    occasions: Int,
    laters: Int,
    delegates: Int
)

object MoveLimits {

  /** 10: a run's judgments, per ask it may make, when its job does not state them: about the
    * ratio of a model ask's cost to a classifier's.
    */
  val JudgmentsPerAsk: Int = 10

  /** These limits, with [[JudgmentsPerAsk]] judgments per ask (at most `Int.MaxValue`), or why
    * not: either negative.
    */
  def of(asks: Int, calls: Int): Either[String, MoveLimits] =
    of(asks, calls, (asks.max(0).toLong * JudgmentsPerAsk).min(Int.MaxValue.toLong).toInt)

  /** These limits, or why not: any negative. */
  def of(
      asks: Int,
      calls: Int,
      judgments: Int,
      occasions: Int = 0,
      laters: Int = 0,
      delegates: Int = 0
  ): Either[String, MoveLimits] =
    if (asks < 0 || calls < 0 || judgments < 0 || occasions < 0 || laters < 0 || delegates < 0)
      Left(
        s"a run's limits are each at least zero: asks $asks, calls $calls, judgments $judgments, occasions $occasions, laters $laters, delegates $delegates"
      )
    else Right(new MoveLimits(asks, calls, judgments, occasions, laters, delegates))

  val Zero: MoveLimits = new MoveLimits(0, 0, 0, 0, 0, 0)
}

/** What a move is: an ask a model answers (text or JSON), a judgment ([[Posed.Judgment]]), a
  * call, a keep, an occasion ([[Keeping.occasion]]), a booking ([[Keeping.later]]) or a run of
  * work started or found ([[Moves.delegate]]). A run's limits count each but keeps
  * ([[MoveLimits]]).
  */
enum MoveKind {
  case Ask, Judge, Call, Keep, Occasion, Later, Delegate
}
