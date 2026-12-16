package grit.edge.http

import java.io.InputStream
import java.nio.charset.StandardCharsets.UTF_8

/** A chunked response's body as a client reads it, a chunk at a time. */
object Chunked {

  /** The next chunk's text, read from `in`; "" for the last chunk. A response that ends inside a
    * chunk fails the test.
    */
  def next(in: InputStream): String = {
    def line(): String = {
      val got = new StringBuilder
      while (!got.endsWith("\r\n")) {
        val b = in.read()
        if (b < 0) throw new java.lang.AssertionError(s"the response ended in a chunk: $got")
        got.append(b.toChar)
      }
      got.dropRight(2).toString
    }
    val size = Integer.parseInt(line().trim, 16)
    val text = new String(in.readNBytes(size), UTF_8)
    val _ = line()
    text
  }
}
