package grit.slack.text

import grit.prose.form.{Block, Mark, Span, Text}

/** Slack's mrkdwn as prose, its texts left in Slack's form for [[Incoming.message]] to resolve. */
object Mrkdwn {

  /** `text`, in mrkdwn as Slack sends it, as prose: each ```` ``` ```` fence code (its
    * escapes undone), each run of lines starting `>` (`&gt;`, as Slack escapes it) a quote,
    * the rest paragraphs, a new one at each blank line, a line break within one kept; marks as
    * [[spans]] reads them.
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

  /** `text`, outside any fence, as paragraphs and quotes. */
  private def prose(text: String): Vector[Block[Nothing]] = {
    // Built in scoped locals: nested vectors folded in a lambda trip capture checking.
    val done = Vector.newBuilder[Block[Nothing]]
    var run = Vector.empty[String]
    var quoting = false
    def flush(): Unit = {
      val read = paragraphs(spans(run.mkString("\n")))
      if (!quoting) done ++= read
      else if (read.nonEmpty) done += Block.Quote(read)
      run = Vector.empty
    }
    text.split("\n", -1).foreach { line =>
      val quote = Quoted.findPrefixMatchOf(line)
      if (quote.nonEmpty != quoting) {
        flush()
        quoting = quote.nonEmpty
      }
      run = run :+ quote.fold(line)(m => line.substring(m.end))
    }
    flush()
    done.result()
  }

  /** A code fence's text, group 1. */
  private val Fence = "```([\\s\\S]*?)```".r

  /** A quoted line's marker. */
  private val Quoted = "^(&gt;|>) ?".r

  /** A `<…>` tag (group 1, kept whole), `` `code` `` (2), `*bold*` (3) or `_italic_` (4). */
  private val Marked =
    """(<[^>\n]*>)|`([^`\n]+)`|(?<![\w*])\*(?=\S)([^*\n]*?\S)\*(?![\w*])|(?<![\w_])_(?=\S)([^_\n]*?\S)_(?![\w_])""".r
}
