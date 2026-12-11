package grit.host.machine

import java.net.InetAddress

import scala.util.control.NonFatal

import grit.core.host.ProcessIdentity

/** This machine and this process, as the operating system names them. */
object LocalMachine {

  /** The name this machine's host gives itself; why not, when it cannot be read. */
  def hostName(): Either[String, String] =
    try Right(InetAddress.getLocalHost.getHostName)
    catch { case NonFatal(e) => Left(s"this host's name cannot be read: $e") }

  /** This process's identity: its host's name (`unknown` when it cannot be read) and this
    * process's pid.
    */
  def identity(): ProcessIdentity = {
    val host =
      try InetAddress.getLocalHost.getHostName
      catch { case NonFatal(_) => "unknown" }
    ProcessIdentity(host, ProcessHandle.current().pid())
  }
}
