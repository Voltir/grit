package grit.slack.text

import grit.prose.form.{Block, Cell, Column, Doc, Item, Level, Mark, Span, Text}
import grit.prose.markdown.Markdown
import grit.slack.event.{ChannelId, Events, UserId}

/** A message as Slack sends it, as grit stores it: the inverse of [[RichText]]. */
object Incoming {

  /** `raw`, a message's text as Slack sends it, as grit stores it: `<@U…>` as `@` and the name
    * `names` gives (the label Slack sent, else the id, when it gives none), grit's own mention
    * (`bot`) removed; `<#C…|name>` as `#name`, and `<#C…|>` or `<#C…>` as `#` and the name
    * `channels` gives, else the id; `<!here>`, `<!channel>`, `<!everyone>` as `@here`,
    * `@channel`, `@everyone`, and another `<!…|label>` as its label; `<url|label>` as `label`
    * when it is `url` with or without its scheme, as `url` when it is a shorter start of that,
    * else as `label (url)`, and `<url>` as `url`; then `&lt;`, `&gt;` and `&amp;` undone;
    * trimmed.
    */
  /** A message as grit stores it: what [[blocks]] reads of `message` (a message's JSON object)
    * written as markdown, then each file it shares as [[Events.files]] names it, a blank line
    * between; `raw`, the message's text, as [[text]] reads it when `message` is `None` or
    * [[blocks]] reads nothing in it. Each text resolved as [[text]] resolves it, the whole
    * trimmed.
    */
  def message(
      raw: String,
      message: Option[ujson.Value],
      bot: UserId,
      names: UserId -> Option[String],
      channels: ChannelId -> Option[String]
  ): String =
    message.flatMap(m => blocks(m).map(m -> _)) match {
      case Some((m, doc)) =>
        val written = Markdown
          .write(doc.mapSpans(s => Span(resolved(s.text, bot, names, channels), s.marks)))
          .trim
        (written +: Events.files(m)).filter(_.nonEmpty).mkString("\n\n")
      case None => text(raw, bot, names, channels)
    }

  /** `message`'s `blocks`, then its legacy `attachments`, as prose; `None` when they hold
    * nothing this reads. Read: `rich_text` (sections, lists at any depth, quotes, preformatted
    * text), `section` (its text, then its fields as a list), `context` (its texts as one
    * paragraph), `header` (a heading of level 2), `divider`, `table` (its first row the column
    * names, their bold dropped) and `data_visualization` (its `fallback` text, when it has one);
    * an attachment's `pretext`, `title` (bold), `text`, `fields` (a list of `title: value`) and
    * `blocks`. Anything else, an image or a button among them, is skipped. Mrkdwn's `*bold*`,
    * `_italic_` and `` `code` `` are read as their marks, as rich text's styles are; a blank
    * line in a text starts a new paragraph. A text is left in Slack's form for [[message]] to
    * resolve: literal text (rich text, `plain_text`, a table's `raw_text`) escaped as Slack
    * escapes mrkdwn, a mention, a channel, a broadcast and a link written as mrkdwn writes them.
    */
  def blocks(message: ujson.Value): Option[Doc[Nothing]] = {
    val read = array(message, "blocks").flatMap(block) ++
      array(message, "attachments").flatMap(attachment)
    Option.when(read.nonEmpty)(Doc(read))
  }

  def text(
      raw: String,
      bot: UserId,
      names: UserId -> Option[String],
      channels: ChannelId -> Option[String]
  ): String = resolved(raw, bot, names, channels).trim

  /** [[text]], untrimmed. */
  private def resolved(
      raw: String,
      bot: UserId,
      names: UserId -> Option[String],
      channels: ChannelId -> Option[String]
  ): String =
    Tag
      .replaceAllIn(
        raw,
        m => scala.util.matching.Regex.quoteReplacement(tag(m.group(1), bot, names, channels))
      )
      .replace("&lt;", "<")
      .replace("&gt;", ">")
      .replace("&amp;", "&")

  private def block(b: ujson.Value): Vector[Block[Nothing]] = string(b, "type") match {
    case Some("rich_text") => rich(array(b, "elements").toList)
    case Some("section") =>
      b.objOpt.flatMap(_.get("text")).flatMap(composed).toVector.flatMap(paragraphs) ++
        listed(array(b, "fields").flatMap(composed))
    case Some("context") =>
      val texts = array(b, "elements").flatMap(composed)
      paragraphs(texts.zipWithIndex.flatMap((t, i) => if (i == 0) t else Span.plain(" ") +: t))
    case Some("header") =>
      b.objOpt
        .flatMap(_.get("text"))
        .flatMap(composed)
        .map(t => Text.of(t))
        .filter(_.plain.trim.nonEmpty)
        .toVector
        .map(t => Block.Heading(Level.of(2), t))
    case Some("divider") => Vector(Block.Rule)
    case Some("table") => table(array(b, "rows").map(_.arrOpt.toVector.flatten))
    case Some("data_visualization") =>
      string(b, "fallback").toVector.flatMap(t => paragraphs(Vector(literal(t))))
    case _ => Vector.empty
  }

  /** A legacy attachment: its texts mrkdwn, its title and field titles plain. */
  private def attachment(a: ujson.Value): Vector[Block[Nothing]] =
    string(a, "pretext").toVector.flatMap(t => paragraphs(mrkdwn(t))) ++
      string(a, "title").filter(_.trim.nonEmpty).toVector.map { t =>
        val title = RichText.escaped(t.trim)
        val linked = string(a, "title_link").fold(title)(href => s"<$href|$title>")
        Block.Paragraph(Text.of(Vector(Span(linked, Set(Mark.Strong)))))
      } ++
      string(a, "text").toVector.flatMap(t => paragraphs(mrkdwn(t))) ++
      listed(array(a, "fields").map { f =>
        val value = mrkdwn(string(f, "value").getOrElse(""))
        string(f, "title").filter(_.trim.nonEmpty) match {
          case Some(t) => literal(s"${t.trim}: ") +: value
          case None => value
        }
      }) ++
      array(a, "blocks").flatMap(block)

  /** A text object's text as spans in Slack's form: mrkdwn read by [[mrkdwn]], `plain_text`
    * escaped.
    */
  private def composed(t: ujson.Value): Option[Vector[Span[Nothing]]] =
    string(t, "type") match {
      case Some("mrkdwn") => string(t, "text").map(mrkdwn)
      case Some("plain_text") => string(t, "text").map(s => Vector(literal(s)))
      case _ => None
    }

  /** Literal text as a span in Slack's form: escaped as Slack escapes mrkdwn. */
  private def literal(text: String): Span[Nothing] = Span.plain(RichText.escaped(text))

  /** Each text that is not blank an item of a bulleted list; nothing when none is. */
  private def listed(texts: Vector[Vector[Span[Nothing]]]): Vector[Block[Nothing]] = {
    val items = texts.map(paragraphs).filter(_.nonEmpty).map(Item(_))
    if (items.isEmpty) Vector.empty else Vector(Block.Bullets(items))
  }

  /** `text`, in mrkdwn, as spans: `*bold*`, `_italic_` and `` `code` `` as their marks, where
    * Slack draws them (a mark's text starts and ends with no space, on one line, with no word
    * character just outside it); everything else, each `<…>` tag whole, as sent.
    */
  private def mrkdwn(text: String): Vector[Span[Nothing]] = {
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

  /** A `<…>` tag (group 1, kept whole), `` `code` `` (2), `*bold*` (3) or `_italic_` (4). */
  private val Marked =
    """(<[^>\n]*>)|`([^`\n]+)`|(?<![\w*])\*(?=\S)([^*\n]*?\S)\*(?![\w*])|(?<![\w_])_(?=\S)([^_\n]*?\S)_(?![\w_])""".r

  /** A rich text block's elements: a run of lists as one list, nested by indent. */
  private def rich(elements: List[ujson.Value]): Vector[Block[Nothing]] = elements match {
    case Nil => Vector.empty
    case e :: rest =>
      depth(e) match {
        case Some(d) =>
          val (lists, after) = nest(elements, d)
          lists ++ rich(after)
        case None =>
          val one: Vector[Block[Nothing]] = string(e, "type") match {
            case Some("rich_text_section") => paragraphs(spans(array(e, "elements")))
            case Some("rich_text_quote") =>
              val inner = paragraphs(spans(array(e, "elements")))
              if (inner.isEmpty) Vector.empty else Vector(Block.Quote(inner))
            case Some("rich_text_preformatted") =>
              val code = array(e, "elements").map(literal).mkString
              if (code.isEmpty) Vector.empty
              else Vector(Block.Code(None, code.stripSuffix("\n").split("\n", -1).toVector))
            case _ => Vector.empty
          }
          one ++ rich(rest)
      }
  }

  /** The indent of a rich text list; `None` for any other element. */
  private def depth(e: ujson.Value): Option[Int] =
    Option.when(string(e, "type").contains("rich_text_list"))(number(e, "indent"))

  /** The lists at the front of `elements` at `at` and deeper, as list blocks: those of one
    * style at `at` in a row as one list, each deeper one inside the item before it; and what
    * follows them.
    */
  private def nest(
      elements: List[ujson.Value],
      at: Int
  ): (Vector[Block[Nothing]], List[ujson.Value]) = {
    // Built in scoped locals: nested vectors folded in a lambda trip capture checking.
    val done = Vector.newBuilder[Block[Nothing]]
    var open: Option[(String, Int, Vector[Item[Nothing]])] = None
    var rest = elements
    var going = true
    while (going) {
      rest match {
        case e :: tail if depth(e).contains(at) =>
          val style = string(e, "style").getOrElse("bullet")
          val items = array(e, "elements").map(s => Item(paragraphs(spans(array(s, "elements")))))
          open match {
            case Some((s, start, before)) if s == style => open = Some((s, start, before ++ items))
            case _ =>
              open.foreach(o => done += list(o))
              open = Some((style, number(e, "offset"), items))
          }
          rest = tail
        case e :: _ if depth(e).exists(_ > at) =>
          val (nested, after) = nest(rest, depth(e).getOrElse(at))
          open match {
            case Some((s, start, before)) if before.nonEmpty =>
              val last = before.length - 1
              open = Some(
                (s, start, before.updated(last, Item(before(last).blocks ++ nested)))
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

  private def list(open: (String, Int, Vector[Item[Nothing]])): Block[Nothing] = open match {
    case ("ordered", offset, items) => Block.Numbered(offset + 1, items)
    case (_, _, items) => Block.Bullets(items)
  }

  /** A table block's rows, the first its column names; nothing with no columns. */
  private def table(rows: Vector[Vector[ujson.Value]]): Vector[Block[Nothing]] = {
    def text(cell: ujson.Value): Text[Nothing] = string(cell, "type") match {
      case Some("raw_text") =>
        Text.of(Vector(Span.plain(RichText.escaped(string(cell, "text").getOrElse("").trim))))
      case Some("rich_text") =>
        Text.of(
          array(cell, "elements").flatMap(e =>
            if (string(e, "type").contains("rich_text_section")) spans(array(e, "elements"))
            else Vector.empty
          )
        )
      case _ => Text.empty
    }
    rows match {
      case names +: cells if names.nonEmpty =>
        val columns = names.map(n =>
          Column(Text.of(text(n).spans.map(s => Span(s.text, s.marks - Mark.Strong))))
        )
        val read: Vector[Vector[Cell[Nothing]]] = cells.map(_.map { c =>
          val t = text(c)
          if (t.plain.trim.isEmpty) Cell.Empty() else Cell.Words(t)
        })
        Vector(Block.table(columns, read))
      case _ => Vector.empty
    }
  }

  /** Rich text's inline elements as spans in Slack's form ([[blocks]]); an element it has no
    * text for (a colour) is skipped.
    */
  private def spans(elements: Vector[ujson.Value]): Vector[Span[Nothing]] =
    elements.flatMap { e =>
      val marks = e.objOpt
        .flatMap(_.get("style"))
        .flatMap(_.objOpt)
        .toVector
        .flatMap(_.collect {
          case ("bold", ujson.Bool(true)) => Mark.Strong
          case ("italic", ujson.Bool(true)) => Mark.Emphasis
          case ("code", ujson.Bool(true)) => Mark.Code
        })
        .toSet
      val text: Option[String] = string(e, "type") match {
        case Some("text") => string(e, "text").map(RichText.escaped)
        case Some("link") =>
          string(e, "url").map(url =>
            string(e, "text")
              .filter(_.nonEmpty)
              .fold(s"<$url>")(t => s"<$url|${RichText.escaped(t)}>")
          )
        case Some("user") => string(e, "user_id").map(u => s"<@$u>")
        case Some("channel") => string(e, "channel_id").map(c => s"<#$c>")
        case Some("usergroup") => string(e, "usergroup_id").map(g => s"<!subteam^$g>")
        case Some("broadcast") => string(e, "range").map(r => s"<!$r>")
        case Some("emoji") => string(e, "name").map(n => s":$n:")
        case Some("date") => string(e, "fallback").map(RichText.escaped)
        case _ => None
      }
      text.toVector.map(Span(_, marks))
    }

  /** Preformatted text's element as written, nothing escaped or resolved: code is literal. */
  private def literal(e: ujson.Value): String = string(e, "type") match {
    case Some("text") => string(e, "text").getOrElse("")
    case Some("link") => string(e, "text").filter(_.nonEmpty).orElse(string(e, "url")).getOrElse("")
    case Some("user") => string(e, "user_id").fold("")("@" + _)
    case Some("channel") => string(e, "channel_id").fold("")("#" + _)
    case Some("broadcast") => string(e, "range").fold("")("@" + _)
    case Some("emoji") => string(e, "name").fold("")(n => s":$n:")
    case _ => ""
  }

  /** `spans` as paragraphs, a new one at each blank line, the line breaks around each dropped;
    * nothing for those that hold only space.
    */
  private def paragraphs(spans: Vector[Span[Nothing]]): Vector[Block[Nothing]] = {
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

  private def array(v: ujson.Value, key: String): Vector[ujson.Value] =
    v.objOpt.flatMap(_.get(key)).flatMap(_.arrOpt).toVector.flatten

  private def string(v: ujson.Value, key: String): Option[String] =
    v.objOpt.flatMap(_.get(key)).flatMap(_.strOpt)

  private def number(v: ujson.Value, key: String): Int =
    v.objOpt.flatMap(_.get(key)).flatMap(_.numOpt).fold(0)(_.toInt)

  /** Each channel link in `raw` (`<#C…|name>`, `<#C…|>`, `<#C…>`), in order, with the name it
    * carries; `None` when it carries none or an empty one.
    */
  def channels(raw: String): Vector[(ChannelId, Option[String])] =
    Tag.findAllMatchIn(raw).flatMap(m => channel(m.group(1))).toVector

  /** The channel `inside` links to, and the name it carries; `None` when it is not a channel. */
  private def channel(inside: String): Option[(ChannelId, Option[String])] =
    Option.when(inside.startsWith("#")) {
      val (target, label) = split(inside)
      (ChannelId(target.drop(1)), label.filter(_.nonEmpty))
    }

  /** `inside`'s target, and its label after the first `|`, if any. */
  private def split(inside: String): (String, Option[String]) =
    inside.indexOf('|') match {
      case -1 => (inside, None)
      case i => (inside.take(i), Some(inside.drop(i + 1)))
    }

  /** A link's scheme, `https://` or `mailto:`. */
  private val Scheme = "^[a-z][a-z0-9+.-]*:(//)?".r

  /** Slack's `<…>` markup: a mention, a channel, a broadcast or a link. */
  private val Tag = "<([^<>]+)>".r

  /** What one `<inside>` becomes. */
  private def tag(
      inside: String,
      bot: UserId,
      names: UserId -> Option[String],
      channels: ChannelId -> Option[String]
  ): String = {
    val (target, label) = split(inside)
    if (target.startsWith("@")) {
      val user = UserId(target.drop(1))
      if (user == bot) "" else "@" + names(user).orElse(label).getOrElse(target.drop(1))
    } else if (target.startsWith("#")) {
      val id = target.drop(1)
      "#" + label.filter(_.nonEmpty).orElse(channels(ChannelId(id))).getOrElse(id)
    } else if (target.startsWith("!"))
      target.drop(1) match {
        case b @ ("here" | "channel" | "everyone") => s"@$b"
        case other => label.getOrElse(other)
      }
    else
      label.fold(target) { l =>
        val bare = Scheme.replaceFirstIn(target, "")
        if (l == target || l == bare) l
        else if (bare.startsWith(l) || target.startsWith(l)) target
        else s"$l ($target)"
      }
  }
}
