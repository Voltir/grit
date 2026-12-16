package grit.core.json

object JsonString {

  /** `text` as a JSON string literal, its quotes, backslashes and control characters escaped. */
  def quoted(text: String): String = ujson.write(ujson.Str(text))
}
