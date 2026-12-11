package grit.core.host

/** Which process on which machine: the machine's name (its host's, or as configured) and the
  * operating system's pid.
  */
final case class ProcessIdentity(machine: MachineName, pid: Long)
