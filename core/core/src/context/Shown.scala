package grit.core.context

import java.time.{Instant, ZoneOffset}

import grit.core.clock.Utc
import grit.core.document.{DocLabel, DocText, Document}
import grit.core.files.KeptPiece
import grit.core.id.TurnSeq
import grit.core.message.{AssistantBlock, Message}
import grit.core.period.{Change, Closing, Ground, Section}
import grit.core.place.Place
import grit.core.prompt.{Fenced, Tag}
import grit.core.store.{
  Acceptance,
  CheckoutState,
  ClosingEntry,
  Entry,
  Nearby,
  Payload,
  Speakers,
  WentOn
}

/** What the model is shown of an entry a window names: the one definition, which an
  * assembler costs and the turn sends.
  */
object Shown {

  /** A message as it is, but a reply with nothing of its reasoning to replay
    * ([[AssistantBlock.Reasoning]]'s `replay` dropped), and a person's, when `speakers` names its author, under a line of
    * its own, "{name} wrote:", and with a pasted grit block, that line included, shown as one
    * ([[pasted]]); a heard message as a person's under "{name} said, not to you:"
    * ("Someone" when `speakers` does not name its author); grit's post the conversation
    * begins with as one user message, [[PostedLead]] then the post as [[pasted]] shows it, so
    * no window opens with an assistant message; grit's continuation note as one user message,
    * as [[continuation]] shows it; a spawned child's note as one
    * user message, [[Spawned]] then the task its parent wrote, as [[pasted]] shows it;
    * a closing entry as one user message, "[record] this conversation
    * so far, written by grit (closed {its UTC date}):", then its prose, its outcome, the
    * lines it resolved and how, and the balance's open lines, its standing lines (those
    * only the assistant said listed apart, as not confirmed) and its agenda, each text the
    * period carried as [[pasted]] shows it; `None` for any other entry.
    */
  def of(entry: Entry, speakers: Speakers): Option[Message] = entry.payload match {
    case Payload.Message(Message.User(text)) => Some(said(entry, text, speakers))
    case Payload.Message(m: Message.Assistant) =>
      // Thinking is bound to the request that produced it, which a window drawn from the
      // store never is: a provider refuses a block replayed under another prefix.
      Some(m.copy(blocks = m.blocks.map {
        case AssistantBlock.Reasoning(text, Some(_)) => AssistantBlock.Reasoning(text, None)
        case b => b
      }))
    case Payload.Message(m) => Some(m)
    case Payload.Heard(text) =>
      val name = speakers.of(entry.id).getOrElse("Someone")
      Some(Message.User(pasted(s"$name$NotToYou\n$text")))
    case Payload.Closed(_, _, closing) =>
      Some(Message.User(record(closing, entry.createdAt)))
    case Payload.Posted(text) => Some(Message.User(s"$PostedLead\n${pasted(text)}"))
    case Payload.Continuation(_, _, reason, checkout, _) =>
      Some(Message.User(continuation(reason, checkout)))
    case Payload.Spawn(_, task, _, _) => Some(Message.User(s"$Spawned\n${pasted(task)}"))
    case _ => None
  }

  /** grit's note a task's next turn begins with ([[Payload.Continuation]]), its words fenced as
    * its note, never escaped: what they say for `reason` (the turn before ended at its limit,
    * its task's check failed, its branch not offered, or its reviewer's findings), then, when
    * `checkout` holds anything, a last paragraph naming what of it follows. After the note, as
    * material, each fenced as a tool's output under the command that read it: a failed check's
    * output, then `checkout`'s diff stat (or, with no file differing from its base, a sentence
    * of the note saying so), its untracked files and its last failed command's flagged lines;
    * and, after a reviewer's findings, those findings fenced as [[Tag.Findings]].
    */
  def continuation(reason: WentOn, checkout: CheckoutState): String = {
    val (words, output) = reason match {
      case WentOn.AtLimit => (Continuing, None)
      case WentOn.Unpushed => (Unpushed, None)
      case WentOn.Unopened => (Unopened, None)
      case findings: WentOn.Findings => (Findings, Some(Fenced.in(Tag.Findings, findings.text)))
      case failed: WentOn.CheckFailed =>
        (checkFailed(failed), Some(Fenced.toolOutput(failed.command.text, failed.tail)))
    }
    val (read, shown) = readOf(checkout)
    (Fenced.noted(words ++ read) +: (output.toVector ++ shown).map(_.rendered)).mkString("\n\n")
  }

  /** The paragraph naming what of `checkout` follows the note, none when nothing does, and each
    * piece that follows it, fenced under the command that read it.
    */
  private def readOf(checkout: CheckoutState): (Vector[String], Vector[Fenced]) = {
    val diff = checkout.diff.toVector.flatMap { d =>
      val stat = Option.when(d.stat.nonEmpty)(
        s"how your branch differs from ${d.base}, committed or not, as read after your last turn" ->
          Fenced.toolOutput(s"git diff --stat $$(git merge-base ${d.base} HEAD)", d.stat)
      )
      val more = if (d.more > 0) Vector(s"… and ${d.more} more") else Vector.empty
      val untracked = Option.when(d.untracked.nonEmpty)(
        "the files git does not track yet" ->
          Fenced.toolOutput(
            "git ls-files --others --exclude-standard",
            (d.untracked ++ more).mkString("\n")
          )
      )
      stat.toVector ++ untracked
    }
    val failed = checkout.failed.toVector.map { f =>
      val how = f.exit.fold("It was killed at its time limit.")(code => s"Exit code $code.")
      "the lines that look like failures in the last command you ran that failed" ->
        Fenced.toolOutput(
          f.command,
          s"$how Its lines that look like failures, each after its line number in its output:\n" +
            f.lines
        )
    }
    val parts = diff ++ failed
    val unchanged = checkout.diff.collect {
      case d if d.stat.isEmpty && d.untracked.isEmpty => s"No file differs from ${d.base}."
      case d if d.stat.isEmpty => s"No file git tracks differs from ${d.base}."
    }
    val names = parts.map(_._1)
    val listed = Option.when(names.nonEmpty) {
      val n = names.size
      if (n == 1) names.mkString
      else names.take(n - 1).mkString(", ") + ", and " + names.drop(n - 1).mkString
    }
    // One block shown is "it", two or more "them".
    val them = if (names.size == 1) "it" else "them"
    val follows = listed.map(l =>
      s"After this note, grit shows $l. Start from $them rather than running commands to find " +
        "this out again."
    )
    val paragraph = (unchanged.toVector ++ follows).mkString(" ")
    (Option.when(paragraph.nonEmpty)(paragraph).toVector, parts.map(_._2))
  }

  /** grit's words after a turn ended at its limit. */
  private val Continuing: Vector[String] = Vector(
    "Your last turn on this task reached its limit and ended. This turn starts afresh: it " +
      "holds the task and your last reply, but not your earlier replies, your tool calls " +
      "or their results.",
    "Start from the next step your last reply names. Do not read again what it already " +
      "records, such as the files it names or what it found in them; read only what that " +
      "step needs and your reply does not say. Do not redo what your last reply says is done."
  )

  /** grit's words after a check passed with its branch not offered ([[WentOn.Unpushed]]). */
  private val Unpushed: Vector[String] = Vector(
    "Your last reply ended the turn, and the task's acceptance command passes, but your " +
      "change has not been offered: either nothing is committed on your branch, or it holds " +
      "commits its remote repository does not have.",
    "Commit your change with git commit, then call offer_pull_request with a title and a " +
      "body. " + Afresh
  )

  /** grit's words after a check passed with its branch pushed and no pull request open
    * ([[WentOn.Unopened]]).
    */
  private val Unopened: Vector[String] = Vector(
    "Your last reply ended the turn, and the task's acceptance command passes and your branch " +
      "is pushed, but no pull request is open for it.",
    "Call offer_pull_request with a title and a body. " + Afresh
  )

  /** grit's words after a reviewer sent findings back on the turn before's reply and branch
    * ([[WentOn.Findings]]): they follow this note, fenced as material.
    */
  private val Findings: Vector[String] = Vector(
    "Your last reply ended the turn, and a reviewer has read it and your branch. Their findings " +
      "follow this note.",
    "Act on each finding: change the code where it asks for a change, commit, and run the " +
      "task's checks again before you reply. In your reply, say for each finding what you " +
      "changed, or why you changed nothing. " + Afresh
  )

  private def Afresh: String =
    "This part of the conversation starts afresh: it holds the task and " +
      "your last reply, but not your earlier replies, your tool calls or their results."

  /** grit's words after the task's acceptance command failed as `failed` says. */
  private def checkFailed(failed: WentOn.CheckFailed): Vector[String] = {
    val how = failed.exit.fold(s": ${WentOn.CheckFailed.ranPast(Acceptance.Longest)}")(code =>
      s" with exit code $code"
    )
    Vector(
      "Your last reply ended the turn without asking to go on, so grit ran the task's " +
        s"acceptance command in the task's directory. It failed$how. The end of its output " +
        "follows this note.",
      "This part of the conversation starts afresh: it holds the task and your last reply, " +
        "but not your earlier replies, your tool calls or their results. Find what the output " +
        "shows is wrong, fix it, and run the command yourself when you can before you say " +
        "the task is done again."
    )
  }

  /** What follows a heard message's author on the line above its text ([[of]]). */
  val NotToYou: String = " said, not to you:"

  /** grit's note a spawned child's task follows ([[Payload.Spawn]]): grit's own words, fenced
    * as its note, never escaped.
    */
  val Spawned: String = Fenced.noted(
    Vector(
      "Another conversation started this run to do one task. The task, as that conversation " +
        "wrote it, follows this note."
    )
  )

  /** What introduces grit's post a conversation begins with ([[of]]). */
  val PostedLead: String =
    s"${SectionTag.Record.tag} this thread begins with grit's post, made at another conversation's request:"

  /** A nearby section as one user message, "[afar] another conversation, shown by grit, still
    * open, at {place.written}:", then each message among `entries` as [[strand]] shows them,
    * under its speaker's name and when it was said. `None` when none of them has text.
    */
  def nearby(place: Place, entries: Vector[Entry], speakers: Speakers): Option[Message] =
    named(
      s"${SectionTag.Afar.tag} another conversation, shown by grit, still open, at ${place.written}:",
      entries,
      speakers
    )

  /** A strand section as one user message, "[strand] a thread this conversation continues,
    * shown by grit, at {place.written}:", then each message among `entries` as a line of its
    * text, as [[pasted]] shows it, after its speaker's name (`speakers`; "Someone" when it names
    * none, "Assistant" for grit's) and when it was said ([[Utc.toDayMinute]]): "Ana, Wed
    * 2026-10-21 14:03 UTC: …". `None` when none of them has text.
    */
  def strand(place: Place, entries: Vector[Entry], speakers: Speakers): Option[Message] =
    named(
      s"${SectionTag.Strand.tag} a thread this conversation continues, shown by grit, at ${place.written}:",
      entries,
      speakers
    )

  /** `header`, then each message among `entries` as a line as [[strand]] shows them; `None`
    * when none of them has text.
    */
  private def named(header: String, entries: Vector[Entry], speakers: Speakers): Option[Message] = {
    val lines = entries.flatMap { e =>
      def by(who: String, text: String) =
        Option.when(text.trim.nonEmpty)(s"$who, ${Utc.toDayMinute(e.createdAt)}: ${pasted(text)}")
      val name = speakers.of(e.id).getOrElse("Someone")
      e.payload match {
        case Payload.Message(Message.User(text)) => by(name, text)
        case Payload.Heard(text) => by(name, text)
        case Payload.Message(Message.Assistant(blocks, _, _, _, _)) =>
          by("Assistant", blocks.collect { case AssistantBlock.Text(t) => t }.mkString("\n"))
        case Payload.Posted(text) => by("Assistant", text)
        case _ => None
      }
    }
    Option.when(lines.nonEmpty)(Message.User((header +: lines).mkString("\n")))
  }

  /** An asked section as one user message, "[afar] the conversation where grit was asked for
    * the post this thread begins with, shown by grit, at {place.written}:", then each message
    * among `entries` as [[strand]] shows them, under its speaker's name and when it was said.
    * `None` when none of them has text.
    */
  def asked(place: Place, entries: Vector[Entry], speakers: Speakers): Option[Message] =
    named(
      s"${SectionTag.Afar.tag} the conversation where grit was asked for the post this thread " +
        s"begins with, shown by grit, at ${place.written}:",
      entries,
      speakers
    )

  /** A closed conversation's closing entry `closing`, at `place`, as one user message:
    * "[afar] another conversation's record, written by grit when it closed on {its UTC
    * date}, at {place.written}: ", then its record as [[of]] shows the conversation's own
    * after that one's "): ".
    */
  def recorded(place: Place, closing: ClosingEntry): Message = {
    val day = closing.entry.createdAt.atOffset(ZoneOffset.UTC).toLocalDate
    Message.User(
      s"${SectionTag.Afar.tag} another conversation's record, written by grit when it closed on " +
        s"$day, at ${place.written}: " + body(closing.closing)
    )
  }

  /** A nearby section as the model is shown it, from those of `entries` in its conversation at
    * the seqs it names: an open one as [[nearby]], a closed one as [[recorded]], a strand's as
    * [[strand]] and an asked one as [[asked]], each with `speakers`.
    * `None` when none of its entries is among `entries`, or none of them has text.
    */
  def section(nearby: Nearby, entries: Vector[Entry], speakers: Speakers): Option[Message] = {
    val bySeq =
      entries.filter(_.conversationId == nearby.conversation).map(e => e.seq -> e).toMap
    nearby match {
      case Nearby.Open(_, place, seqs) => this.nearby(place, seqs.flatMap(bySeq.get), speakers)
      case Nearby.Along(_, place, seqs) => strand(place, seqs.flatMap(bySeq.get), speakers)
      case Nearby.Asked(_, place, seqs) => asked(place, seqs.flatMap(bySeq.get), speakers)
      case Nearby.Closed(_, place, seq) =>
        bySeq.get(seq).flatMap(ClosingEntry.of).map(recorded(place, _))
    }
  }

  /** A brief, the document [[grit.core.document.DocumentSearch.briefOf]] found, as one user
    * message: its [[briefText]].
    */
  def brief(document: Document): Message = Message.User(briefText(document))

  /** A brief's text as a window or a harness's session opens with it: fenced in [[Tag.Brief]],
    * with `briefed`, the UTC date it was written.
    */
  def briefText(document: Document): String =
    Fenced
      .in(
        Tag.Brief,
        DocText.value(document.text),
        "briefed" -> document.written.atOffset(ZoneOffset.UTC).toLocalDate.toString
      )
      .rendered

  /** A session's digest ([[grit.core.session.SessionDigest]]) as one user message, fenced in
    * [[Tag.SessionLog]].
    */
  def sessionLog(digest: String): Message =
    Message.User(Fenced.in(Tag.SessionLog, digest).rendered)

  /** A document as one user message: "[doc] {label}, at {place.written}, {the UTC date it was
    * written}:", then its text as [[pasted]] shows it, then its pointer's line
    * ([[grit.core.document.Pointer.shown]]) when it has one.
    */
  def document(document: Document, label: DocLabel): Message = {
    val day = document.written.atOffset(ZoneOffset.UTC).toLocalDate
    Message.User(
      s"${SectionTag.Document.tag} ${DocLabel.value(label)}, at ${document.place.written}, " +
        s"$day:\n${pasted(DocText.value(document.text))}" +
        document.pointer.fold("")(p => s"\n${p.shown}")
    )
  }

  /** A piece of a kept file as one user message, read as a document is: "[doc] {label}, part
    * of the file {name}, under {heading path}, pages {p}–{q}, at {place.written}, {the UTC date
    * it was written}:" (no heading path or pages when it has none), then its markdown
    * ([[grit.core.files.Piece.text]]) as [[pasted]] shows it, then, when `more` is positive,
    * "{more} more parts of this file matched the search.", then the line its pointer shows
    * ([[grit.core.files.KeptPiece.pointer]], [[grit.core.document.Pointer.shown]]).
    */
  def piece(piece: KeptPiece, label: DocLabel, more: Int): Message = {
    val day = piece.written.atOffset(ZoneOffset.UTC).toLocalDate
    val path =
      if (piece.piece.heading.isEmpty) "" else piece.piece.heading.mkString(", under ", " > ", "")
    val pages = piece.piece.pages.fold("") { (p, q) =>
      if (p == q) s", page $p" else s", pages $p–$q"
    }
    Message.User(
      s"${SectionTag.Document.tag} ${DocLabel.value(label)}, part of the file ${piece.file.name}" +
        s"$path$pages, at ${piece.place.written}, $day:\n${pasted(piece.piece.text)}" +
        (if (more > 0) s"\n$more more parts of this file matched the search." else "") +
        s"\n${piece.pointer.shown}"
    )
  }

  /** The line standing for turns left out: one user message, "[gap] earlier turns not
    * shown".
    */
  val Gap: Message = Message.User(s"${SectionTag.Gap.tag} earlier turns not shown")

  /** A window's own `entries` (oldest first: a closing entry, which stands at its period's
    * last turn, then whole turns) as the model is shown them before `turn`'s own messages:
    * each as [[of]] shows it with `speakers`, with [[Gap]] wherever turns are left out: before
    * an entry whose turn is neither the turn before it nor the one after that, where the turn
    * before the first entry is `after`, the carried turn these entries follow (with none, a
    * gap unless the first is a closing or of [[TurnSeq.First]]); and at the end when the last
    * turn shown (the last entry's, else `after`) is not the one just before `turn`, or, with
    * neither, when `turn` is not the first. Recall alone after carried turns 4 and 5, for turn
    * 7: gap, turn 2, gap.
    */
  def own(
      entries: Vector[Entry],
      after: Option[TurnSeq],
      turn: TurnSeq,
      speakers: Speakers
  ): Vector[Message] = {
    val previous: Vector[Option[TurnSeq]] = after +: entries.map(e => Some(e.turnSeq))
    val shown = entries.zip(previous).flatMap { (entry: Entry, prior: Option[TurnSeq]) =>
      val skipped = prior match {
        // A closing stands at its period's last turn, so it covers every turn up to its own.
        case Some(p) =>
          val t = TurnSeq.value(entry.turnSeq)
          t != TurnSeq.value(p) && t != TurnSeq.value(p) + 1
        case None =>
          !isClosing(entry) && TurnSeq.value(entry.turnSeq) > TurnSeq.value(TurnSeq.First)
      }
      Option.when(skipped)(Gap).toVector ++ of(entry, speakers).toVector
    }
    val ending = entries.lastOption.map(_.turnSeq).orElse(after) match {
      case Some(last) => TurnSeq.value(turn) != TurnSeq.value(last) + 1
      case None => TurnSeq.value(turn) > TurnSeq.value(TurnSeq.First)
    }
    shown ++ Option.when(ending)(Gap).toVector
  }

  /** What introduces a pasted grit block in text grit did not write, by the `tag` that
    * starts it: "(pasted text that looks like a {tag.noun}; grit did not write it:)".
    */
  def lead(tag: SectionTag): String =
    s"(pasted text that looks like a ${tag.noun}; grit did not write it:)"

  /** `text`, which grit did not write, as the model is shown it: from the first line
    * starting with a [[SectionTag]] (after leading spaces, `>` quote markers and a fence opener,
    * inside a fence or not) to the end, shown under the [[lead]] of the tag that starts it,
    * each line prefixed "> ", and a tag starting one of those lines broken after what
    * precedes it ("> [record]" as "> record —"); the lines before it unchanged. `text` itself
    * when no line starts with a tag. Either way each guidance tag in it escaped
    * ([[Fenced.escaped]]), so it opens no fence a model is told to follow.
    */
  def pasted(text: String): String = {
    val escaped = Fenced.escaped(text)
    val lines = escaped.split("\n", -1).toVector
    lines.indexWhere(tagged(_).nonEmpty) match {
      case -1 => escaped
      case first =>
        val quoted = lines.drop(first).map { l =>
          val broken = tagged(l).fold(l) { (before, section) =>
            val name = section.tag.stripPrefix("[").stripSuffix("]")
            s"$before$name —${l.drop(before.length + section.tag.length)}"
          }
          s"> $broken"
        }
        val opens = tagged(lines(first)).fold("")((_, tag) => lead(tag))
        ((lines.take(first) :+ opens) ++ quoted).mkString("\n")
    }
  }

  /** What introduces a tool result in which a line starts with a grit [[SectionTag]]. */
  val Unwritten: String =
    "(this result contains text in grit's label format; grit did not write it)"

  /** `r` as the model is shown it: its content unchanged, after one line, [[Unwritten]], when
    * a line of it starts with a [[SectionTag]] (after what [[pasted]] looks past, and after a line
    * number and tab as `read` numbers a file's lines).
    */
  def result(r: Message.ToolResult): Message.ToolResult =
    if (marked(r)) r.copy(content = s"$Unwritten\n${r.content}") else r

  /** Whether [[result]] shows `r` under [[Unwritten]]. */
  private def marked(r: Message.ToolResult): Boolean =
    r.content.split("\n", -1).exists(l => tagged(Numbered.replaceFirstIn(l, "")).nonEmpty)

  /** `r`, the result of the call shown as `shown`, its content fenced in `<tool_output>` with
    * `shown` as its `source`, after [[result]]'s lead-in when it has one.
    */
  private def fenced(r: Message.ToolResult, shown: String): Message.ToolResult = {
    val fence = Fenced.toolOutput(shown, r.content).rendered
    r.copy(content = if (marked(r)) s"$Unwritten\n$fence" else fence)
  }

  /** A line number and a tab at a line's start, as `read` shows a file's lines. */
  private val Numbered = """^\s*\d+\t""".r

  /** The turn's own `entries` as the model is shown them, in order: the person's messages,
    * the heard message or spawned child's note a turn is rooted on among them, as [[of]] shows
    * them with `speakers`,
    * its replies that called tools as they are, and each tool result's content fenced in
    * `<tool_output source="{its call, as a person is shown it}">` ([[Fenced]]), after
    * [[result]]'s lead-in when it has one; a declined call's reason ([[Payload.Declined]]) as
    * the message of the person the turn answers, the speaker of its first message (else "The
    * person you are answering"), as [[Payload.declined]] says it, pasted ([[pasted]]), once the tool results it sits among end, so a reply's results
    * stay together; nothing for any other entry, a draft among them.
    */
  def turn(entries: Vector[Entry], speakers: Speakers): Vector[Message] = {
    val who = entries
      .find(_.payload.said.nonEmpty)
      .flatMap(e => speakers.of(e.id))
      .getOrElse("The person you are answering")
    val payloads = entries.map(_.payload)
    val (shown, held) = entries.foldLeft((Vector.empty[Message], Vector.empty[Message])) {
      case ((out, held), e) =>
        val message = e.payload match {
          case Payload.Message(Message.User(text)) => Some(said(e, text, speakers))
          case Payload.Heard(_) | Payload.Posted(_) | Payload.Continuation(_, _, _, _, _) |
              Payload.Spawn(_, _, _, _) =>
            of(e, speakers)
          case Payload.Message(m) => Some(m)
          case Payload.Exchange(reply) => Some(reply)
          case Payload.Result(r, shown) => Some(fenced(r, shown))
          case _ => None
        }
        (e.payload, message) match {
          case (d: Payload.Declined, _) =>
            (out, held :+ Message.User(pasted(Payload.declined(who, d, payloads))))
          case (_, Some(r: Message.ToolResult)) => (out :+ r, held)
          case (_, Some(m)) => (out ++ held :+ m, Vector.empty)
          case (_, None) => (out, held)
        }
    }
    shown ++ held
  }

  /** A person's message `text`, the entry `entry`, as [[of]] shows it. */
  private def said(entry: Entry, text: String, speakers: Speakers): Message.User =
    Message.User(pasted(speakers.of(entry.id).fold(text)(name => s"$name wrote:\n$text")))

  /** The tag `line` starts with, after what may precede a pasted one: spaces, `>` quote
    * markers (markdown's and Slack's), and a fence opener on the tag's own line; that
    * prefix and the tag, or `None` for none. [[pasted]] breaks the tag after exactly
    * this prefix.
    */
  private def tagged(line: String): Option[(String, SectionTag)] = {
    val before = Before.findPrefixOf(line).getOrElse("")
    SectionTag.values.find(l => line.startsWith(l.tag, before.length)).map(before -> _)
  }

  /** Spaces and `>` markers, then an optional fence opener and spaces. */
  private val Before = """[ \t]*(?:>[ \t]*)*(?:(?:```|~~~)[ \t]*)?""".r

  private def isClosing(entry: Entry): Boolean = entry.payload match {
    case Payload.Closed(_, _, _) => true
    case _ => false
  }

  private def record(closing: Closing, at: Instant): String = {
    val day = at.atOffset(ZoneOffset.UTC).toLocalDate
    s"${SectionTag.Record.tag} this conversation so far, written by grit (closed $day): " + body(
      closing
    )
  }

  /** A Standing line only the assistant said, as a record shows it: an open question, "Open:
    * whether "{text}" (the assistant said so; nothing confirmed it)". `text` as given: a caller
    * pastes it where grit did not write it.
    */
  def unconfirmed(text: String): String =
    // The wording is measured: a model restated a plain list as fact, and hedged more often
    // with this form. Rewording it needs a new measurement.
    s"Open: whether \"$text\" (the assistant said so; nothing confirmed it)"

  /** `closing` as a record shows it after its header: its prose, its outcome, the lines it
    * resolved and how, and the balance's open lines, its standing lines (those only the
    * assistant said listed apart, as not confirmed) and its agenda; each text grit carried
    * from the period as [[pasted]] shows it, since the writer can copy a person's words.
    */
  private def body(closing: Closing): String = {
    val flows = closing.flows
    val balance = closing.balance
    val settled = flows.changes.collect { case Change.Resolved(l, how) =>
      if (how.trim.isEmpty) pasted(l.text) else s"${pasted(l.text)} — ${pasted(how.trim)}"
    }
    def list(title: String, lines: Vector[String]): Vector[String] =
      Option.when(lines.nonEmpty)(lines.map(l => s"- $l").mkString(s"$title:\n", "\n", "")).toVector
    val agenda = balance.in(Section.Agenda).map(l => pasted(l.text))
    // Standing only the assistant said is listed apart (ADR 0018), each line recast as an open
    // question ([[unconfirmed]]).
    val (claimed, confirmed) =
      balance.in(Section.Standing).partition(_.ground.contains(Ground.Claimed))
    (pasted(flows.prose) +:
      (flows.outcome.map(o => s"Outcome: ${pasted(o)}").toVector ++
        list("Settled then", settled) ++
        list("Still open", balance.in(Section.Open).map(l => pasted(l.text))) ++
        list("Standing", confirmed.map(l => pasted(l.text))) ++
        list(
          "Standing, said by the assistant and not confirmed",
          claimed.map(l => unconfirmed(pasted(l.text)))
        ) ++
        Option.when(agenda.nonEmpty)(s"Topics so far: ${agenda.mkString("; ")}").toVector))
      .mkString("\n")
  }
}
