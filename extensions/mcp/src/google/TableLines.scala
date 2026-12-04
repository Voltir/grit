package grit.mcp.google

import grit.prose.form.{Block, Cell, Column, Doc, Text}
import grit.prose.markdown.Markdown

/** A markdown table under `columns` whose rows an answer gives as parts of their own: each row
  * one line, as Markdown writes a table's, so a pipe in a cell is escaped and a line break is a
  * space, and no cell ends early.
  */
private[mcp] final class TableLines(columns: Vector[String]) {

  /** The header row and its rule, the lines an answer's head ends with. */
  def header: Vector[String] = lines(Vector.empty)

  /** `cells`, in the columns' order, as one row's line. */
  def row(cells: Vector[String]): String = lines(Vector(cells)).drop(2).mkString(" ")

  private def lines(rows: Vector[Vector[String]]): Vector[String] =
    Markdown
      .write(
        Doc(
          Vector(
            Block.table(
              columns.map(c => Column(Text.plain(c))),
              rows.map(_.map(c => Cell.Words(Text.plain(c))))
            )
          )
        )
      )
      .split("\n")
      .toVector
}

private[mcp] object TableLines {

  /** `text` as a JSON string, so no quote or line break in text from outside grit reads as
    * grit's.
    */
  def quoted(text: String): String = ujson.write(ujson.Str(text))
}
