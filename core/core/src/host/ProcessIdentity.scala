package grit.core.host

/** Which process on which host something is: the name its host gives itself, and the
  * operating system's `pid` for the process. Read once, by `grit.host`, and passed to what
  * records it (the engine's row, an edge's registration).
  */
final case class ProcessIdentity(host: String, pid: Long)
