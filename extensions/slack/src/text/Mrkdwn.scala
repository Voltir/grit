package grit.slack.text

import grit.prose.form.{Block, Item, Mark, Span, Text}

/** Slack's mrkdwn as prose, its texts left in Slack's form for [[Incoming.message]] to resolve. */
object Mrkdwn {

  /** `text`, in mrkdwn as Slack sends it, as prose: each ```` ``` ```` fence code (its
    * escapes undone), each run of lines starting `>` (`&gt;`, as Slack escapes it) a quote,
    * each run of lines starting a list item (`1. `, `- `, `• `, …) a list, the rest paragraphs,
    * a new one at each blank line, a line break within one kept; marks as [[spans]] reads them,
    * `~strike~` left as text (prose has no such mark).
    */
  def read(text: String): Vector[Block[Nothing]] = {
    // Built in scoped locals: nested vectors folded in a lambda trip capture checking.
    val done = Vector.newBuilder[Block[Nothing]]
    var at = 0
    Fence.findAllMatchIn(text).foreach { m =>
      done ++= prose(text.substring(at, m.start))
      val code = m.group(1).replace("&lt;", "<").replace("&gt;", ">").replace("&amp;", "&")
      val lines = code.stripPrefix("\n").stripSuffix("\n")
      if (lines.nonEmpty) done += Block.Code(None, lines.split("\n", -1).toVector)
      at = m.end
    }
    done ++= prose(text.substring(at))
    done.result()
  }

  /** `text`, one line or more of mrkdwn, as spans: `*bold*`, `_italic_` and `` `code` `` as
    * their marks, where Slack draws them (a mark's text starts and ends with no space, on one
    * line, with no word character just outside it); everything else, each `<…>` tag whole, as
    * sent.
    */
  private[text] def spans(text: String): Vector[Span[Nothing]] = {
    // Built in scoped locals: nested vectors folded in a lambda trip capture checking.
    val done = Vector.newBuilder[Span[Nothing]]
    var at = 0
    Marked.findAllMatchIn(text).foreach { m =>
      done += Span.plain(text.substring(at, m.start))
      val marked: Option[(String, Mark)] = Option(m.group(2))
        .map(_ -> Mark.Code)
        .orElse(Option(m.group(3)).map(_ -> Mark.Strong))
        .orElse(Option(m.group(4)).map(_ -> Mark.Emphasis))
      done += marked.fold(Span.plain(m.matched))((t, mark) => Span(t, Set(mark)))
      at = m.end
    }
    done += Span.plain(text.substring(at))
    done.result().filter(_.text.nonEmpty)
  }

  /** Literal text as a span in Slack's form: escaped as Slack escapes mrkdwn. */
  private[text] def literal(text: String): Span[Nothing] = Span.plain(RichText.escaped(text))

  /** `spans` as paragraphs, a new one at each blank line, the line breaks around each dropped;
    * nothing for those that hold only space.
    */
  private[text] def paragraphs(spans: Vector[Span[Nothing]]): Vector[Block[Nothing]] = {
    // Built in scoped locals: nested vectors folded in a lambda trip capture checking.
    val done = Vector.newBuilder[Vector[Span[Nothing]]]
    var run = Vector.empty[Span[Nothing]]
    spans.foreach { s =>
      s.text.split("\n[ \t]*\n\\s*", -1).toVector.zipWithIndex.foreach { (part, i) =>
        if (i > 0) {
          done += run
          run = Vector.empty
        }
        run = run :+ Span(part, s.marks)
      }
    }
    done += run
    done.result().flatMap { r =>
      val trimmed = r.zipWithIndex.map { (s, i) =>
        val head = if (i == 0) s.text.dropWhile(_ == '\n') else s.text
        Span(if (i == r.length - 1) head.reverse.dropWhile(_ == '\n').reverse else head, s.marks)
      }
      Option.when(trimmed.exists(_.text.trim.nonEmpty))(Block.Paragraph(Text.of(trimmed)))
    }
  }

  /** One list item as a run of lists reads it: its depth, whether its list is ordered, its
    * list's first number less one, and the item.
    */
  private[text] final case class ListRun(
      depth: Int,
      ordered: Boolean,
      offset: Int,
      items: Vector[Item[Nothing]]
  )

  /** The lists at the front of `elements` at `at` and deeper, as list blocks: those of one kind
    * at `at` in a row as one list, counting from the first's number, each deeper one inside the
    * item before it; and what follows them. `listed` reads an element as items of a list, or
    * `None` for one that is none.
    */
  private[text] def nest[E](
      elements: List[E],
      at: Int,
      listed: E -> Option[ListRun]
  ): (Vector[Block[Nothing]], List[E]) = {
    // Built in scoped locals: nested vectors folded in a lambda trip capture checking.
    val done = Vector.newBuilder[Block[Nothing]]
    var open: Option[ListRun] = None
    var rest = elements
    var going = true
    while (going) {
      rest.headOption.flatMap(e => listed(e)) match {
        case Some(l) if l.depth == at =>
          open match {
            case Some(o) if o.ordered == l.ordered =>
              open = Some(o.copy(items = o.items ++ l.items))
            case _ =>
              open.foreach(o => done += list(o))
              open = Some(l)
          }
          rest = rest.drop(1)
        case Some(l) if l.depth > at =>
          val (nested, after) = nest(rest, l.depth, listed)
          open match {
            case Some(o) if o.items.nonEmpty =>
              val last = o.items.length - 1
              open = Some(
                o.copy(items = o.items.updated(last, Item(o.items(last).blocks ++ nested)))
              )
            case _ => done ++= nested
          }
          rest = after
        case _ => going = false
      }
    }
    open.foreach(o => done += list(o))
    (done.result(), rest)
  }

  private def list(l: ListRun): Block[Nothing] =
    if (l.ordered) Block.Numbered(l.offset + 1, l.items) else Block.Bullets(l.items)

  /** `text`, outside any fence, as paragraphs, quotes and lists: a run of lines starting
    * `1. ` (or `1) `) a numbered list, of lines starting `- `, `* `, `• ` or `◦ ` a bulleted
    * one, a line under an item that starts no item joining it, one indented two spaces more
    * than the item before it nested under that item; a blank line ends a list.
    */
  private def prose(text: String): Vector[Block[Nothing]] = {
    // Built in scoped locals: nested vectors folded in a lambda trip capture checking.
    val done = Vector.newBuilder[Block[Nothing]]
    var plain = Vector.empty[String]
    var quoted = Vector.empty[String]
    var items = Vector.empty[Typed]
    def flush(): Unit = {
      done ++= paragraphs(spans(plain.mkString("\n")))
      plain = Vector.empty
      val inner = if (quoted.isEmpty) Vector.empty else prose(quoted.mkString("\n"))
      if (inner.nonEmpty) done += Block.Quote(inner)
      quoted = Vector.empty
      val read: List[ListRun] = items.toList.map(t =>
        ListRun(t.depth, t.ordered, t.number - 1, Vector(Item(paragraphs(spans(t.text)))))
      )
      var rest = read
      while (rest.nonEmpty) {
        val (lists, after) = nest(rest, rest.headOption.fold(0)(_.depth), l => Some(l))
        done ++= lists
        rest = after
      }
      items = Vector.empty
    }
    text.split("\n", -1).foreach { line =>
      (Quoted.findPrefixMatchOf(line), Listing.findPrefixMatchOf(line)) match {
        case (Some(q), _) =>
          if (plain.nonEmpty || items.nonEmpty) flush()
          quoted = quoted :+ line.substring(q.end)
        case (None, Some(m)) =>
          if (plain.nonEmpty || quoted.nonEmpty) flush()
          val number = Option(m.group(2)).flatMap(_.toIntOption)
          items = items :+ Typed(
            m.group(1).length / 2,
            number.nonEmpty,
            number.getOrElse(1),
            line.substring(m.end)
          )
        case (None, None) if items.nonEmpty && line.trim.nonEmpty =>
          val last = items.length - 1
          items = items.updated(last, items(last).joined(line.trim))
        case (None, None) =>
          if (items.nonEmpty || quoted.nonEmpty) flush()
          plain = plain :+ line
      }
    }
    flush()
    done.result()
  }

  /** A list item as typed: its depth (its indent, two spaces a level), whether it is numbered,
    * its number, and its text, its lines joined by line breaks.
    */
  private final case class Typed(depth: Int, ordered: Boolean, number: Int, text: String) {
    def joined(line: String): Typed = copy(text = text + "\n" + line)
  }

  /** A list item's marker: its indent (group 1), and its number (2) when it is numbered. */
  private val Listing = """^( *)(?:(\d{1,9})[.)]|[-*•◦]) +""".r

  /** A code fence's text, group 1. */
  private val Fence = "```([\\s\\S]*?)```".r

  /** A quoted line's marker. */
  private val Quoted = "^(&gt;|>) ?".r

  /** A `<…>` tag (group 1, kept whole), `` `code` `` (2), `*bold*` (3) or `_italic_` (4). */
  private val Marked =
    """(<[^>\n]*>)|`([^`\n]+)`|(?<![\w*])\*(?=\S)([^*\n]*?\S)\*(?![\w*])|(?<![\w_])_(?=\S)([^_\n]*?\S)_(?![\w_])""".r
}
