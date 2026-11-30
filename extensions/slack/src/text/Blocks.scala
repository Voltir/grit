package grit.slack.text

import grit.prose.form.{Block, Cell, Column, Doc, Item, Level, Mark, Span, Text}

import Mrkdwn.{literal, paragraphs}

/** A Slack message's blocks and legacy attachments as prose: the inverse of [[RichText]]. */
object Blocks {

  /** `message`'s `blocks`, then its legacy `attachments`, as prose; `None` when they hold
    * nothing this reads. Read: `rich_text` (sections, lists at any depth, quotes, preformatted
    * text), `section` (its text, then its fields as a list), `context` (its texts as one
    * paragraph), `header` (a heading of level 2), `divider`, `table` (its first row the column
    * names, their bold dropped) and `data_visualization` (its `fallback` text, when it has one);
    * an attachment's `pretext`, `title` (bold), `text`, `fields` (a list of `title: value`) and
    * `blocks`. Anything else, an image or a button among them, is skipped. Mrkdwn is read by
    * [[Mrkdwn.read]], and rich text's styles as their marks. A text is left in Slack's form,
    * for [[Incoming.message]] to resolve: literal text (rich text, `plain_text`, a table's
    * `raw_text`) escaped as Slack escapes mrkdwn, a mention, a channel, a broadcast and a link
    * written as mrkdwn writes them.
    */
  def read(message: ujson.Value): Option[Doc[Nothing]] = {
    val read = array(message, "blocks").flatMap(block) ++
      array(message, "attachments").flatMap(attachment)
    Option.when(read.nonEmpty)(Doc(read))
  }

  private def block(b: ujson.Value): Vector[Block[Nothing]] = string(b, "type") match {
    case Some("rich_text") => rich(array(b, "elements").toList)
    case Some("section") =>
      b.objOpt.flatMap(_.get("text")).flatMap(composed).toVector.flatMap(Mrkdwn.read) ++
        listed(array(b, "fields").flatMap(composed))
    case Some("context") =>
      Mrkdwn.read(array(b, "elements").flatMap(composed).mkString(" "))
    case Some("header") =>
      b.objOpt
        .flatMap(_.get("text"))
        .flatMap(string(_, "text"))
        .filter(_.trim.nonEmpty)
        .toVector
        .map(t => Block.Heading(Level.of(2), Text.of(Vector(literal(t.trim)))))
    case Some("divider") => Vector(Block.Rule)
    case Some("table") => table(array(b, "rows").map(_.arrOpt.toVector.flatten))
    case Some("data_visualization") =>
      string(b, "fallback").toVector.flatMap(t => paragraphs(Vector(literal(t))))
    case _ => Vector.empty
  }

  /** A legacy attachment: its texts mrkdwn, its title and field titles plain. */
  private def attachment(a: ujson.Value): Vector[Block[Nothing]] =
    string(a, "pretext").toVector.flatMap(Mrkdwn.read) ++
      string(a, "title").filter(_.trim.nonEmpty).toVector.map { t =>
        val title = RichText.escaped(t.trim)
        val linked = string(a, "title_link").fold(title)(href => s"<$href|$title>")
        Block.Paragraph(Text.of(Vector(Span(linked, Set(Mark.Strong)))))
      } ++
      string(a, "text").toVector.flatMap(Mrkdwn.read) ++
      listed(array(a, "fields").map { f =>
        val value = string(f, "value").getOrElse("")
        string(f, "title").filter(_.trim.nonEmpty) match {
          case Some(t) => s"${RichText.escaped(t.trim)}: $value"
          case None => value
        }
      }) ++
      array(a, "blocks").flatMap(block)

  /** A text object's text as mrkdwn: mrkdwn as sent, `plain_text` escaped. */
  private def composed(t: ujson.Value): Option[String] = string(t, "type") match {
    case Some("mrkdwn") => string(t, "text")
    case Some("plain_text") => string(t, "text").map(RichText.escaped)
    case _ => None
  }

  /** Each mrkdwn text that is not blank an item of a bulleted list; nothing when none is. */
  private def listed(texts: Vector[String]): Vector[Block[Nothing]] = {
    val items = texts.map(Mrkdwn.read).filter(_.nonEmpty).map(Item(_))
    if (items.isEmpty) Vector.empty else Vector(Block.Bullets(items))
  }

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
              val code = array(e, "elements").map(written).mkString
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
      case Some("raw_text") => Text.of(Vector(literal(string(cell, "text").getOrElse("").trim)))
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

  /** Rich text's inline elements as spans in Slack's form ([[read]]); an element it has no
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
  private def written(e: ujson.Value): String = string(e, "type") match {
    case Some("text") => string(e, "text").getOrElse("")
    case Some("link") => string(e, "text").filter(_.nonEmpty).orElse(string(e, "url")).getOrElse("")
    case Some("user") => string(e, "user_id").fold("")("@" + _)
    case Some("channel") => string(e, "channel_id").fold("")("#" + _)
    case Some("broadcast") => string(e, "range").fold("")("@" + _)
    case Some("emoji") => string(e, "name").fold("")(n => s":$n:")
    case _ => ""
  }

  private def array(v: ujson.Value, key: String): Vector[ujson.Value] =
    v.objOpt.flatMap(_.get(key)).flatMap(_.arrOpt).toVector.flatten

  private def string(v: ujson.Value, key: String): Option[String] =
    v.objOpt.flatMap(_.get(key)).flatMap(_.strOpt)

  private def number(v: ujson.Value, key: String): Int =
    v.objOpt.flatMap(_.get(key)).flatMap(_.numOpt).fold(0)(_.toInt)
}
