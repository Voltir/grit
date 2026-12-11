package grit.host.machine

import java.net.InetAddress

import scala.util.control.NonFatal

import grit.core.host.{MachineName, ProcessIdentity}

/** This machine and this process, as the operating system names them. */
object LocalMachine {

  /** The name this machine's host gives itself; why not, when it cannot be read. */
  def hostName(): Either[String, String] =
    try Right(InetAddress.getLocalHost.getHostName)
    catch { case NonFatal(e) => Left(s"this host's name cannot be read: $e") }

  def identity(machine: MachineName): ProcessIdentity =
    ProcessIdentity(machine, ProcessHandle.current().pid())
}
