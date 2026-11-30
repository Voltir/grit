package grit.slack.text

import grit.prose.form.{Block, Doc, Item, Span, Text}
import grit.prose.markdown.Markdown
import grit.slack.event.{ChannelId, Events, UserId}

/** A message as Slack sends it, as grit stores it. */
object Incoming {

  /** A message as grit stores it: read into prose, then written as markdown, a line break as a
    * bare newline ([[Markdown.Newline.Break]]). The prose is
    * `message`'s blocks and legacy attachments ([[Blocks.read]]) when it is a message's JSON
    * holding any that reader reads, then each file it shares as [[Events.files]] names it, a
    * paragraph each; else `raw`, the message's mrkdwn text ([[Mrkdwn.read]]). In each text:
    * `<@U…>` as `@` and the name `names` gives (the label Slack sent, else the id, when it gives
    * none), grit's own mention (`bot`) removed; `<#C…|name>` as `#name`, and `<#C…|>` or
    * `<#C…>` as `#` and the name `channels` gives, else the id; `<!here>`, `<!channel>`,
    * `<!everyone>` as `@here`, `@channel`, `@everyone`, and another `<!…|label>` as its label;
    * `<url|label>` as `label` when it is `url` with or without its scheme, as `url` when it is a
    * shorter start of that, else as `label (url)`, and `<url>` as `url`; then `&lt;`, `&gt;`
    * and `&amp;` undone. A paragraph or heading is trimmed of spaces at its ends, and dropped
    * when that leaves it empty (one that held only grit's mention). Past [[MaxChars]] it is cut
    * at a block or line break near that, and ends with a line `[cut: N more characters]`.
    */
  def message(
      raw: String,
      message: Option[ujson.Value],
      bot: UserId,
      names: UserId -> Option[String],
      channels: ChannelId -> Option[String]
  ): String = {
    val read: Vector[Block[Nothing]] = message.flatMap(m => Blocks.read(m).map(m -> _)) match {
      case Some((m, doc)) =>
        doc.blocks ++ Events.files(m).map(f => Block.Paragraph(Text.of(Vector(Span.plain(f)))))
      case None => Mrkdwn.read(raw)
    }
    val resolving = Doc(read).mapSpans(s => Span(resolved(s.text, bot, names, channels), s.marks))
    capped(Markdown.write(Doc(kept(resolving.blocks)), Markdown.Newline.Break).trim)
  }

  /** The most characters grit stores of one message; a longer one is cut, and says so. */
  val MaxChars: Int = 4000

  /** `text` cut to [[MaxChars]] at most, as [[message]] says: at its last block break, else
    * line break, else space, found in the last quarter before the cap; else at the cap itself.
    */
  private def capped(text: String): String =
    if (text.length <= MaxChars) text
    else {
      val found = Vector("\n\n", "\n", " ")
        .map(text.lastIndexOf(_, MaxChars))
        .find(_ >= MaxChars * 3 / 4)
        .getOrElse(MaxChars)
      // Never between the halves of a surrogate pair.
      val at = if (text(found - 1).isHighSurrogate) found - 1 else found
      s"${text.take(at)}\n\n[cut: ${text.length - at} more characters]"
    }

  /** `blocks` with each paragraph and heading trimmed of spaces at its ends, those left empty
    * dropped, within quotes and list items too; a quote, item or list left empty dropped.
    */
  private def kept(blocks: Vector[Block[Nothing]]): Vector[Block[Nothing]] = blocks.flatMap {
    case Block.Paragraph(t) => trimmed(t).map(Block.Paragraph(_))
    case Block.Heading(level, t) => trimmed(t).map(Block.Heading(level, _))
    case Block.Quote(inner) =>
      val k = kept(inner)
      Option.when(k.nonEmpty)(Block.Quote(k))
    case Block.Bullets(items) =>
      val k = items.map(i => Item(kept(i.blocks))).filter(_.blocks.nonEmpty)
      Option.when(k.nonEmpty)(Block.Bullets(k))
    case Block.Numbered(start, items) =>
      val k = items.map(i => Item(kept(i.blocks))).filter(_.blocks.nonEmpty)
      Option.when(k.nonEmpty)(Block.Numbered(start, k))
    case other => Some(other)
  }

  /** `t` without spaces at its ends; `None` when nothing else is left. */
  private def trimmed(t: Text[Nothing]): Option[Text[Nothing]] = {
    def space(c: Char) = c == ' ' || c == '\t'
    val spans = t.spans.filter(_.text.nonEmpty)
    val last = spans.length - 1
    val cut = spans.zipWithIndex.map { (s, i) =>
      val head = if (i == 0) s.text.dropWhile(space) else s.text
      Span(if (i == last) head.reverse.dropWhile(space).reverse else head, s.marks)
    }
    Option.when(cut.exists(_.text.trim.nonEmpty))(Text.of(cut))
  }

  /** `raw`'s tags resolved and its escapes undone, as [[message]] says. */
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
