package grit.prose.markdown

import grit.prose.form.{Block, Cell, Chart, Doc, Text}

/** Markdown in, prose out: the subset a model writes by habit ([[Blocks]], [[Inlines]]).
  * Total: any string is some prose, and nothing here throws.
  */
object Markdown {

  /** A whole piece of markdown, as prose. A single newline inside a paragraph is a line break
    * under [[Newline.Break]] and a space under [[Newline.Space]]; a line ending in `\` or two
    * spaces is a break under both. An emphasis or code span left unclosed is literal text; a
    * code fence left unclosed runs to the end.
    *
    * A fence whose language is `chart` -- pandoc's braced form, `{.chart type=bar title="…"}`,
    * or CommonMark's bare info string, `chart type=bar title="…"` -- holding a pipe table is a
    * chart ([[grit.prose.form.Chart.of]]): `type` one of `bar` (when not given), `line`,
    * `area` or `pie`, `title` required, `values` what the numbers are; a value bare or in
    * double quotes, inside which `\"` is a quote and `\\` a backslash; another key is
    * ignored. One that makes no chart is its title (strong, when given) and its table; one
    * whose body is no table, its lines as code.
    */
  def parse(text: String, newline: Newline = Newline.Break): Doc[Nothing] =
    Doc(Blocks.parse(lines(text), open = false, newline))

  /** What a single newline inside a paragraph means. */
  enum Newline {

    /** A line break: a reply, as a chat shows the lines a model wrote. */
    case Break

    /** A space: a document, its lines wrapped at its source's width, as CommonMark reads it. */
    case Space
  }

  /** The start of markdown still arriving -- a reply as it streams -- as prose that the
    * rest will only extend: an unclosed span runs to the end, a delimiter or a line that
    * may yet turn into a block marker is held back until it has, an unclosed chart fence is
    * held back whole, and any other unclosed fence is code. So each prefix renders close to the last, rather than flipping between
    * literal markers and styled text as tokens land.
    */
  def parsePrefix(text: String): Doc[Nothing] =
    Doc(Blocks.parse(lines(held(text)), open = true, Newline.Break))

  /** `doc` as markdown, for a reader, not for [[parse]]: a table's cells as they print
    * ([[grit.prose.form.Cell.printed]]), a line break as `\` at its line's end, or as a bare
    * newline under [[Newline.Break]], which [[parse]] reads back under that newline alone (an
    * empty line a lone `\` under both; a space in a heading or a cell), a list at any depth, a chart as pandoc's braced fence (`~~~` when its
    * attributes hold a backtick) around its table. Each span's text is written whole and bare, but
    * for what a block needs escaped: a line's leading block marker, `.` or `)` after a line's
    * leading digits, `#` in a heading and `|` in a cell. Of a doc whose text holds no `\`,
    * backtick, bracket, `<`, `!`, `*` or `_`, this is [[writeExact]]'s markdown; of any other,
    * [[parse]] may read back another doc.
    */
  def write(doc: Doc[Nothing], newline: Newline = Newline.Space): String =
    Blocks.write(doc.blocks, _ => false, newline).mkString("\n")

  /** `doc` as markdown for [[parse]] to read back, as [[write]] writes it but for a `\`,
    * backtick, bracket, `<`, `!`, `*` or `_` in text, escaped where [[parse]] would otherwise
    * read it as markup and bare elsewhere. [[parse]] reads back exactly a doc it made, but for
    * a number column (as words), a marked span starting or ending in a space, and a span
    * marked strong then one marked emphasis ending inside a word.
    */
  def writeExact(doc: Doc[Nothing]): String =
    Blocks.write(doc.blocks, Inlines.Markup, Newline.Space).mkString("\n")

  /** A chart as a model writes one, [[write]]'s own form of it: the example [[chartGuide]]
    * refers to.
    */
  val chartExample: String = {
    val days = Vector(Vector("Mon", "3", "1"), Vector("Tue", "5", "0"), Vector("Wed", "2", "2"))
    Chart
      .of(
        Chart.Kind.Bar,
        "Leads per day",
        Some("Leads"),
        Vector("Day", "Won", "Lost"),
        days.map(_.map(c => Cell.Words(Text.plain(c))))
      )
      .fold(_ => "", c => write(Doc(Vector(Block.Chart(c)))))
  }

  /** What a model is told of when to write a table, in words for any edge. */
  val tableGuide: String =
    "When your reply sets several things side by side on the same measures, such as the " +
      "rows of a tool's results, write them as a table rather than as a list: a header row " +
      "naming the measures, then one row for each thing, so a reader compares them down each " +
      "column. Where a few of the numbers compare, a chart may go with the table."

  /** What a model is told of when and how to write a chart, in words for any edge, which shows
    * it [[chartExample]] beside them.
    */
  val chartGuide: String =
    "When your reply compares a few numbers across a handful of things (counts per day, " +
      "totals per outcome, from any tool's results), write them as a chart, a fenced block " +
      "like the chart example, rather than as a list or text bars. `type` is bar, line, area " +
      "or pie; a pie has one column of numbers, every one above 0. `title` is required, and " +
      "`values` says what the numbers are. The first column names the things compared; each " +
      "other column is one set of numbers, under its name. Where a chart cannot be drawn, its " +
      "title and table are shown instead."

  /** `text` split into lines, carriage returns dropped. */
  private def lines(text: String): Vector[String] =
    text.replace("\r", "").split("\n", -1).toVector

  /** A last line that could still become a block marker -- `#`, `-`, `1.`, a fence being
    * typed -- whose meaning the next token decides.
    */
  private val Pending = """^(?:#{1,6}|[-*+_]{1,2}|\d{1,9}[.)]?|`{1,2}|~{1,2}|`{3,}.*|~{3,}.*)$""".r

  /** `text` without what the next token may still change the meaning of: a last line that
    * is [[Pending]], a table row still arriving, and a table whose delimiter row has not
    * arrived (until it does, its header would read as a paragraph).
    */
  private def held(text: String): String = {
    val all = text.split("\n", -1).toVector
    val settled = all.dropRight(1)
    val partial = all.lastOption.getOrElse("")
    var s = settled.length
    while (s > 0 && settled(s - 1).trim.startsWith("|")) s -= 1
    val table = settled.drop(s)
    val unsettledTable = table.nonEmpty && !table.lift(1).exists(Blocks.Delimiter.matches)
    val last = partial.dropWhile(c => c == ' ' || c == '\t' || c == '>')
    val holdLast = partial.trim.startsWith("|") || (last.nonEmpty && Pending.matches(last))
    if (unsettledTable) (settled.take(s) :+ "").mkString("\n")
    else if (holdLast) (settled :+ "").mkString("\n")
    else text
  }
}
