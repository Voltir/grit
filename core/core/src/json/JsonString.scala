package grit.core.json

object JsonString {

  /** `text` as a JSON string literal: quoted, every quote, backslash and control character in it
    * escaped, so no quote or line break in text from outside grit reads as grit's.
    */
  def quoted(text: String): String = ujson.write(ujson.Str(text))
}
