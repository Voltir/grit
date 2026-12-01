package grit.turn

import grit.core.agenda.Agenda
import grit.core.id.{EntryId, ToolCallId, TurnRef, WorkflowId}
import grit.core.message.{AssistantBlock, Message}
import grit.core.place.Place
import grit.core.prompt.{Fenced, Tag}
import grit.core.provider.ModelRequest
import grit.core.store.{Entry, Payload}

/** A turn's short summary: what the summary model is asked, and what of its reply is kept.
  * The summary is written from the turn's own messages alone, so it reads on its own
  * wherever it is retrieved.
  */
object TurnSummary {

  val System: String = Fenced.told(
    "You write the memory of a conversation. Summarise the exchange below in one or two " +
      "sentences: what was asked, and what was answered or decided. Keep names, numbers, " +
      "file names and identifiers exactly as written. Reply with the summary only."
  )

  // The three labelled lines an item's summary replies with ([[read]]), as both its system
  // prompt and its ask word them. Before them, since an object's vals are set in order.
  private val Labelled: String =
    "three lines and nothing else:\n" +
      "Summary: one or two sentences: what was asked, and what was answered or decided. Keep " +
      "names, numbers, file names and identifiers exactly as written.\n" +
      "Topic: the name of the topic this exchange belongs to, at most four words. If the " +
      "topic already has a name, repeat it.\n" +
      "About: one line saying what the topic covers so far, this exchange included."

  /** The system prompt when the summary also names and describes the turn's item. */
  val AgendaSystem: String = Fenced.told(
    "You write the memory of a conversation. Read the exchange below and reply with exactly " +
      Labelled
  )

  /** What a summary asked on the turn's prefix is told, as a user message after the reply
    * ([[asking]]).
    */
  val Ask: String =
    "That is the end of this exchange. Now write the memory of it, which is kept and read " +
      "later away from this conversation: one or two sentences on what the person asked in " +
      "their last message and what was answered or decided since. Keep names, numbers, file " +
      "names and identifiers exactly as written. Write it plainly, in no persona's voice. Do " +
      "not call a tool. Reply with the summary only."

  /** [[Ask]] when the summary also names and describes the turn's item: its three labelled
    * lines ([[read]]) in place of the summary alone.
    */
  val AgendaAsk: String =
    Ask.stripSuffix("Reply with the summary only.") + "Reply with exactly " + Labelled

  /** What the request says of an item with no name yet. Worded so it has nothing a model
    * could repeat as a name: "Topic so far: new, not yet named." came back live as the
    * name "new, not yet named".
    */
  val ItemUnnamed: String = "This exchange starts a topic that has no name yet: give it one."

  /** The most words an item's name keeps. */
  val NameWords = 4

  /** How much of a tool result the summary model sees. The store keeps all of it. */
  val ToolResultChars = 2000

  /** The id of `turn`'s summary entry. */
  def id(turn: TurnRef): EntryId =
    EntryId(s"summary:${WorkflowId.value(turn.workflowId)}")

  /** The request that summarises the turn whose entries are `own`, as one transcript fenced in
    * `<transcript>`, each tool result's content within [[ToolResultChars]] in its own
    * `<tool_output>`. With `item`, the item its message is in, as it stands, it also asks for
    * the item's name and what it covers ([[read]]), its name and about so far fenced in
    * `<document>` before the transcript. Its system text ends with [[Fenced.Rule]].
    */
  def request(own: Vector[Entry], item: Option[Agenda.Item] = None): ModelRequest = {
    val payloads = own.map(_.payload)
    val lines = payloads.flatMap(line(_, payloads))
    val transcript = Fenced(Tag.Transcript, Vector.empty, Fenced.joined(lines)).rendered
    item match {
      case None => ModelRequest(System, Vector(Message.User(transcript)))
      case Some(t) =>
        ModelRequest(AgendaSystem, Vector(Message.User(s"${soFar(t)}\n\n$transcript")))
    }
  }

  /** The summary asked as one more call after the request it shapes: `reply`, then the ask as
    * grit's note ([[Fenced.noted]]), so it is never taken for the person's words: [[Ask]];
    * with `item`, the item as it stands, [[AgendaAsk]] after its name and about so far fenced
    * in `<document>`, as [[request]] asks them. Its system prompt, tools, tool use and stable
    * messages are the request's.
    */
  def asking(reply: Message.Assistant, item: Option[Agenda.Item]): ModelRequest -> ModelRequest =
    r => {
      val ask = item.fold(Vector(Ask))(t => Vector(soFar(t), AgendaAsk))
      r.copy(messages = r.messages :+ reply :+ Message.User(Fenced.noted(ask)))
    }

  /** The request that summarises `turn` on its own prefix ([[Turn.SummaryAsk.OnPrefix]]), its
    * loop's answer kept as `kept`: the request that answer's call was sent, rebuilt from
    * `showing` under `system` as [[TurnShown.sentBefore]] says with `stubs`, `zoned`, `place`
    * and `shape`, then [[asking]] after the answer, of the item `all`, the conversation's
    * entries, place its message in. Fails as [[TurnShown.sentBefore]] does.
    */
  def onPrefix(
      all: Vector[Entry],
      showing: TurnShown.Showing,
      turn: TurnRef,
      kept: EntryId,
      system: String,
      stubs: Map[ItemRef, String],
      zoned: Option[TurnOffer.Zoned],
      place: Place,
      shape: ModelRequest -> ModelRequest
  ): Either[TurnFailure, ModelRequest] =
    TurnShown
      .sentBefore(system, showing, turn, kept, stubs, zoned, place, shape)
      .map((sent, reply) => asking(reply, TurnAgenda.itemOf(all, turn))(sent))

  // What the summary of `item`'s exchange is told of the item as it stands.
  private def soFar(item: Agenda.Item): String =
    item.name.fold(ItemUnnamed)(n =>
      "Topic so far:\n" +
        Fenced.in(Tag.Document, n + item.summary.fold("")(a => s" (about: $a)")).rendered
    )

  /** The request that summarises `turn`, from `all` of its conversation's entries: its own,
    * asking after its item too when it has one. The summary step's own request.
    */
  def of(all: Vector[Entry], turn: TurnRef): ModelRequest =
    request(TurnShown.own(all, turn), TurnAgenda.itemOf(all, turn))

  /** A summary as [[read]] reads it: the turn's `summary`, and its item's `name` and what
    * it is `about`, when the reply gave both.
    */
  final case class Read(summary: String, item: Option[(String, String)])

  /** The summary in `reply`, and the item lines when it has them: `Summary:`, `Topic:` and
    * `About:` (any case, markdown emphasis ignored), a label's text running to the next
    * label, text before the first label standing for a missing `Summary:`. Three unlabelled
    * lines are read as those three lines in order. Otherwise, without a summary, the whole
    * text is the summary. `None` when it has no text. A name is cut to [[NameWords]] words.
    */
  def read(reply: Message.Assistant): Option[Read] =
    text(reply).map { whole =>
      val Label = """(?i)^[*_#\s]*(summary|topic|about)[*_\s]*:[*_\s]*(.*)$""".r
      val labelled = whole.linesIterator.toVector.foldLeft(Vector.empty[(String, String)]) {
        (acc, line) =>
          line match {
            case Label(label, rest) => acc :+ (label.toLowerCase -> rest.trim)
            case other =>
              acc.lastOption match {
                case Some((label, text)) => acc.dropRight(1) :+ (label -> s"$text\n$other".trim)
                case None => acc :+ ("" -> other.trim)
              }
          }
      }
      def field(label: String): Option[String] =
        labelled.collectFirst { case (l, t) if l == label => t.trim }.filter(_.nonEmpty)
      val lines = whole.linesIterator.map(_.trim).filter(_.nonEmpty).toVector
      if (
        labelled.forall(_._1.isEmpty) && lines.size == 3 && lines.lift(1).exists(!_.contains(':'))
      ) {
        // Three bare lines: the asked-for lines without their labels (seen live with
        // gemini-2.5-flash-lite). A name has no colon; a transcript's "User: ..." line does.
        val name = lines.lift(1).map(cleanName).filter(_.nonEmpty)
        Read(lines.headOption.getOrElse(whole), name.zip(lines.lift(2)))
      } else
        // Text before the first label is the summary when `Summary:` is missing (also
        // seen live): the model wrote the summary and labelled only the other lines.
        field("summary").orElse(field("").filter(_ => labelled.exists(_._1.nonEmpty))) match {
          case None => Read(whole, None)
          case Some(summary) =>
            val name = field("topic").map(cleanName).filter(_.nonEmpty)
            Read(summary, name.zip(field("about").map(_.linesIterator.mkString(" "))))
        }
    }

  private def cleanName(raw: String): String =
    raw
      .replaceAll("""[*_"“”`]""", "")
      .split("\\s+")
      .toVector
      .filter(_.nonEmpty)
      .take(NameWords)
      .mkString(" ")
      .stripSuffix(".")

  /** The summary in `reply`: its text, trimmed; `None` when it has none. */
  def text(reply: Message.Assistant): Option[String] =
    Some(AssistantBlock.text(reply.blocks).trim)
      .filter(_.nonEmpty)

  /** `payload`'s line of the transcript among `payloads`, as the parts of its fence: what was
    * said, material, a declined call's reason as the user's ([[Payload.declined]]); a tool
    * result's head as grit's words, then its content, cut, in `<tool_output>`.
    */
  private def line(payload: Payload, payloads: Vector[Payload]): Option[Vector[Fenced.Part]] =
    payload match {
      case Payload.Exchange(reply) => line(Payload.Message(reply), payloads)
      // The heard message an unprompted turn is rooted on.
      case Payload.Heard(text) => Some(Vector(Fenced.Part.Material(s"Overheard: $text")))
      case Payload.Result(Message.ToolResult(id, content, isError), shown) =>
        val kind = if (isError) "Tool error" else "Tool result"
        Some(
          Vector(
            Fenced.Part.Words(s"$kind (${ToolCallId.value(id)}):"),
            Fenced.Part.In(Fenced.toolOutput(shown, content.take(ToolResultChars)))
          )
        )
      case Payload.Message(Message.User(text)) =>
        Some(Vector(Fenced.Part.Material(s"User: $text")))
      case d: Payload.Declined =>
        Some(Vector(Fenced.Part.Material(Payload.declined("User", d, payloads))))
      case Payload.Message(Message.Assistant(blocks, _, _, _, _)) =>
        val said = blocks.collect {
          case AssistantBlock.Text(t) => t
          case AssistantBlock.ToolCall(id, name, arguments) =>
            s"[called $name (${ToolCallId.value(id)}) with ${arguments.render()}]"
        }
        Option.when(said.nonEmpty)(
          Vector(Fenced.Part.Material(s"Assistant: ${said.mkString("\n")}"))
        )
      // A result kept with no call shown is shown under its call's id.
      case Payload.Message(r: Message.ToolResult) =>
        line(Payload.Result(r, ToolCallId.value(r.callId)), payloads)
      // A post is the first entry of a turn that never runs, so never a summarised turn's;
      // grit's continuation note, an occasion and a spawned child's root are grit's, not what
      // the turn did.
      case Payload.Summary(_) | Payload.Query(_) | (_: Payload.Window) | (_: Payload.Prefix) |
          Payload.Agenda(_) | Payload.Attempt(_) | Payload.Ask(_, _, _) | Payload.Closed(_, _, _) |
          Payload.Draft(_) | Payload.Posted(_) | Payload.Continuation(_, _, _, _, _) |
          Payload.Occasion(_, _, _) | Payload.Spawn(_, _, _, _) =>
        None
    }
}
