package grit.edge.http

/** Where a held answer's lines go. */
trait Lines extends caps.SharedCapability {

  /** `line` sent and flushed; false once the client has gone, and nothing more is sent. */
  def send(line: String): Boolean
}

/** What a request is answered with. */
enum Answer {
  case Whole(response: Response)

  /** 200, text, a line at a time while `body` runs; the response ends when `body` returns.
    * `body` should return once a send is false, or on interrupt, as [[Listener.close]] interrupts
    * it.
    */
  case Held(body: Lines^ => Unit)
}
