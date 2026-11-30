package grit.slack.text

import grit.prose.form.{Block, Doc, Mark, Span, Text}
import grit.prose.markdown.Markdown
import grit.slack.event.{ChannelId, UserId}

import utest.*

/** [[Incoming]]: a person's Slack text as grit stores it. */
object IncomingTests extends TestSuite {

  private val bot = UserId("UBOT")
  private val names: UserId -> Option[String] = Map(UserId("UANA") -> "Ana Lima").get
  private val channels: ChannelId -> Option[String] = Map(ChannelId("C2") -> "ops").get

  val tests = Tests {
    test("grit's own mention is removed, and the text trimmed") {
      stored("<@UBOT> what are places?", bot, names, channels) ==> "what are places?"
      stored("so, <@UBOT>, what now", bot, names, channels) ==> "so, , what now"
    }

    test("another person's mention is their name, or their id when it is not known") {
      stored("ask <@UANA> or <@UZED>", bot, names, channels) ==> "ask @Ana Lima or @UZED"
      stored("ask <@UZED|zed>", bot, names, channels) ==> "ask @zed"
    }

    test("channels, broadcasts and links are written out; the escapes are undone") {
      stored("see <#C1|general>", bot, names, channels) ==> "see #general"
      stored("<!here> <!channel> <!everyone> <!subteam^S1|@devs>", bot, names, channels) ==>
        "@here @channel @everyone @devs"
      stored(
        "<https://example.com|the docs> or <https://example.com/x>",
        bot,
        names,
        channels
      ) ==>
        "the docs (https://example.com) or https://example.com/x"
      stored("a &lt; b &amp;&amp; c &gt; d", bot, names, channels) ==> "a < b && c > d"
      // Undone once, `&amp;` last: a person who typed "&lt;" sees it as typed.
      stored("&amp;lt;", bot, names, channels) ==> "&lt;"
    }

    test("a link whose label is its address is written once: the label, or the address it cuts") {
      stored(
        "<https://example.com/a|example.com/a> <mailto:ana@x.io|ana@x.io> <https://x.io|https://x.io>",
        bot,
        names,
        channels
      ) ==> "example.com/a ana@x.io https://x.io"
      stored("<https://github.com/o/r/pull/12|github.com/o/r>", bot, names, channels) ==>
        "https://github.com/o/r/pull/12"
    }

    test("a channel link is its own name, else the name it is known by, else its id") {
      stored("in <#C2|general>, <#C2|>, <#C2> or <#C3|>", bot, names, channels) ==>
        "in #general, #ops, #ops or #C3"
    }

    test("channels reads each channel link with the name it carries, none when it is empty") {
      Incoming.channels("<#C1|general> <#C2|> <@UANA> <#C3> <https://x.y|z> <#C1|general>") ==>
        Vector(
          ChannelId("C1") -> Some("general"),
          ChannelId("C2") -> None,
          ChannelId("C3") -> None,
          ChannelId("C1") -> Some("general")
        )
    }

    test("a pasted grit label, quoted as Slack sends it, arrives as the label defence reads it") {
      stored(
        "&gt; [record] closed today",
        bot,
        names,
        channels
      ) ==> "> [record] closed today"
    }

    test("blocks RichText writes read back as the markdown of the doc they were written from") {
      Vector(
        "plain, **strong**, *stressed* and `code`, a < b & c > d",
        "one\n\ntwo\nthree",
        "- one\n- two\n  - under two\n- three",
        "3. three\n4. four",
        "> quoted **words**",
        "```\nval x = 1\nx + 1\n```",
        "| Owner | Leads |\n|---|---|\n| Ana | 1,200 |\n| **Bo** | 3 |",
        "above\n\n---\n\nbelow"
      ).foreach { md =>
        val doc = Markdown.parse(md)
        Incoming.message("fallback", Some(posted(doc)), bot, names, channels) ==>
          Markdown.write(doc, Markdown.Newline.Break)
      }
    }

    test(
      "what RichText loses: a heading reads back as a bold line, a link as its text's link is stored"
    ) {
      val doc = Markdown.parse("# Title\n\nsee [the plan](https://example.com/plan)")
      Incoming.message("fallback", Some(posted(doc)), bot, names, channels) ==>
        "**Title**\n\nsee the plan (https://example.com/plan)"
    }

    test("an app's report is stored as its blocks' markdown, its table's rows included") {
      val report = ujson.read(resource("/the-report-blocks.json"))
      Incoming.message(report("text").str, Some(report), bot, names, channels) ==>
        Vector(
          "**Weekly signups** on example.com: 85 from 2,879 visits, up 12% on last week.",
          "",
          "| Source | Visits | Signups |",
          "|---|---|---|",
          "| Search | 1,204 | 38 |",
          "| Direct | 860 | 21 |",
          "| Newsletter | 412 | 17 |",
          "| Social | 305 | 6 |",
          "| Referral | 98 | 3 |",
          "",
          "Data through Sunday & refreshed daily"
        ).mkString("\n")
    }

    test("a person's mrkdwn text is stored as the markdown of the prose it reads as") {
      val raw = "<@UBOT> hi <@UANA>, *see* _this_\n<https://example.com/q3|the plan>"
      Mrkdwn.read(raw) ==> Vector(
        Block.Paragraph(
          Text(
            Vector(
              Span.plain("<@UBOT> hi <@UANA>, "),
              Span("see", Set(Mark.Strong)),
              Span.plain(" "),
              Span("this", Set(Mark.Emphasis)),
              Span.plain("\n<https://example.com/q3|the plan>")
            )
          )
        )
      )
      Incoming.message(raw, None, bot, names, channels) ==>
        "hi @Ana Lima, **see** *this*\nthe plan (https://example.com/q3)"
    }

    test("a person's numbered lines are a numbered list, and a quoted line before words a quote") {
      stored(
        "<@UBOT> two things:\n1. the *Q3 plan*: <https://example.com/q3|plan>\n2. ask <@UANA>",
        bot,
        names,
        channels
      ) ==> "two things:\n\n1. the **Q3 plan**: plan (https://example.com/q3)\n2. ask @Ana Lima"
      stored("&gt; [record] closed today\nwhy did this close?", bot, names, channels) ==>
        "> [record] closed today\n\nwhy did this close?"
    }

    test("bullet lines are a list: a line under an item joins it, one indented two nests") {
      stored(
        "to do:\n• call _Ana_\n  about the plan\n• ship it\n    - the api\n    - the docs\n- then rest\nthat's all",
        bot,
        names,
        channels
      ) ==> Vector(
        "to do:",
        "",
        "- call *Ana*",
        "  about the plan",
        "- ship it",
        "  - the api",
        "  - the docs",
        "- then rest",
        "  that's all"
      ).mkString("\n")
    }

    test("a number inside a line, or a star or dash with no space after, is no list") {
      stored("launched\nin 2024. we grew\n*-x* and -y", bot, names, channels) ==>
        "launched\nin 2024. we grew\n**-x** and -y"
    }

    test("a paragraph of grit's mention alone leaves no blank lines, and one it starts no space") {
      def section(t: String) =
        ujson.Obj("type" -> "section", "text" -> ujson.Obj("type" -> "mrkdwn", "text" -> t))
      val said = ujson.Obj(
        "blocks" -> ujson.Arr(section("first"), section("<@UBOT>"), section("<@UBOT> second"))
      )
      Incoming.message("fallback", Some(said), bot, names, channels) ==> "first\n\nsecond"
    }

    test("a person's rich text resolves its mentions and links as their text does") {
      val raw = "<@UBOT> ask <@UANA> about <https://example.com/q3|the plan> in <#C2|ops>"
      val said = ujson.Obj(
        "blocks" -> ujson.Arr(
          ujson.Obj(
            "type" -> "rich_text",
            "elements" -> ujson.Arr(
              ujson.Obj(
                "type" -> "rich_text_section",
                "elements" -> ujson.Arr(
                  ujson.Obj("type" -> "user", "user_id" -> "UBOT"),
                  ujson.Obj("type" -> "text", "text" -> " ask "),
                  ujson.Obj("type" -> "user", "user_id" -> "UANA"),
                  ujson.Obj("type" -> "text", "text" -> " about "),
                  ujson
                    .Obj("type" -> "link", "url" -> "https://example.com/q3", "text" -> "the plan"),
                  ujson.Obj("type" -> "text", "text" -> " in "),
                  ujson.Obj("type" -> "channel", "channel_id" -> "C2")
                )
              )
            )
          )
        )
      )
      val stored = Incoming.message(raw, Some(said), bot, names, channels)
      stored ==> "ask @Ana Lima about the plan (https://example.com/q3) in #ops"
      stored ==> Incoming.message(raw, None, bot, names, channels)
    }

    test("mrkdwn's bold, italic and code are read as their marks, never inside a word or a tag") {
      val said = ujson.Obj(
        "blocks" -> ujson.Arr(
          ujson.Obj(
            "type" -> "section",
            "text" -> ujson.Obj(
              "type" -> "mrkdwn",
              "text" -> "*done* _soon_ `x_y` at <https://example.com/_draft_|the draft> by snake_case_name, 2*3*4"
            )
          )
        )
      )
      Incoming.message("fallback", Some(said), bot, names, channels) ==>
        "**done** *soon* `x_y` at the draft (https://example.com/_draft_) by snake_case_name, 2*3*4"
    }

    test("a message whose blocks hold nothing read, or that has none, is stored as its text") {
      val image = ujson.Obj(
        "blocks" -> ujson.Arr(
          ujson.Obj(
            "type" -> "image",
            "image_url" -> "https://example.com/c.png",
            "alt_text" -> "c"
          )
        )
      )
      Incoming.message("see <@UANA>", Some(image), bot, names, channels) ==> "see @Ana Lima"
      Incoming.message("see <@UANA>", None, bot, names, channels) ==> "see @Ana Lima"
    }

    test("legacy attachments are read as text: pretext, a bold title, text, then fields") {
      val said = ujson.Obj(
        "attachments" -> ujson.Arr(
          ujson.Obj(
            "pretext" -> "Deploy finished",
            "title" -> "api 1.4.2",
            "text" -> "All checks passed for <@UANA>",
            "fields" -> ujson.Arr(
              ujson.Obj("title" -> "Region", "value" -> "eu-west"),
              ujson.Obj("title" -> "Took", "value" -> "4m")
            )
          )
        )
      )
      Incoming.message("fallback", Some(said), bot, names, channels) ==>
        "Deploy finished\n\n**api 1.4.2**\n\nAll checks passed for @Ana Lima\n\n- Region: eu-west\n- Took: 4m"
    }

    test("a file shared with blocks is named after their markdown, as after text") {
      val said = ujson.Obj(
        "blocks" -> ujson.Arr(
          ujson.Obj(
            "type" -> "section",
            "text" -> ujson.Obj("type" -> "mrkdwn", "text" -> "the plan")
          )
        ),
        "files" -> ujson.Arr(ujson.Obj("name" -> "q3.pdf"))
      )
      Incoming.message("the plan [file: q3.pdf]", Some(said), bot, names, channels) ==>
        "the plan\n\n[file: q3.pdf]"
    }
  }

  /** `raw`, a message's text alone, as [[Incoming.message]] stores it. */
  private def stored(
      raw: String,
      bot: UserId,
      names: UserId -> Option[String],
      channels: ChannelId -> Option[String]
  ): String = Incoming.message(raw, None, bot, names, channels)

  /** `doc` as the blocks of the posts RichText renders it as, in one message's JSON. */
  private def posted(doc: Doc[Nothing]): ujson.Value =
    ujson.Obj("blocks" -> ujson.Arr.from(RichText.render(doc).flatMap(_.blocks.value)))

  private def resource(path: String): String =
    Option(getClass.getResourceAsStream(path))
      .map(s => new String(s.readAllBytes(), java.nio.charset.StandardCharsets.UTF_8))
      .getOrElse(throw new java.lang.AssertionError(s"$path is missing"))
}
