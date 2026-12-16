package grit.host.machine

import java.nio.file.attribute.PosixFilePermissions
import java.nio.file.{Files, Path}

import scala.jdk.CollectionConverters.*

import utest.*

/** [[LocalListening]] over a directory of its own per test. */
object LocalListeningTests extends TestSuite {

  private def fresh(): Path = Files.createTempDirectory("listening").resolve("admissions")

  private def mode(p: Path): String =
    PosixFilePermissions.toString(Files.getPosixFilePermissions(p))

  /** Whether this process holds a lock on `p`, as `/proc/locks` lists it by inode. */
  private def lockedHere(p: Path): Boolean = {
    val inode = Files.getAttribute(p, "unix:ino").toString
    val pid = ProcessHandle.current().pid().toString
    Files
      .readAllLines(Path.of("/proc/locks"))
      .asScala
      .map(_.trim.split("\\s+").toVector)
      .exists(w =>
        w.lift(4).contains(pid) && w.lift(5).exists(_.split(':').lastOption.contains(inode))
      )
  }

  private def listed(dir: Path): Vector[(String, String)] =
    Files
      .list(dir.resolve("listening"))
      .iterator
      .asScala
      .toVector
      .sortBy(_.toString)
      .map(p => (p.getFileName.toString, Files.readString(p)))

  val tests = Tests {
    test(
      "serving writes this process's one locked address, replacing the one before, and the client"
    ) {
      val dir = fresh()
      val first = LocalListening.serving(dir, "127.0.0.1", 4100, "#!/bin/sh\n")
      val second = LocalListening.serving(dir, "::1", 4101, "#!/usr/bin/env bash\n")
      // Read after the lock is checked: closing this process's channel on it lets the lock go.
      val locked = Files.list(dir.resolve("listening")).iterator.asScala.toVector.map(lockedHere)
      (
        first,
        second,
        listed(dir).map(_._2),
        locked,
        Files.readString(dir.resolve("grit")),
        mode(dir.resolve("grit"))
      ) ==> (
        Right(()),
        Right(()),
        Vector("[::1]:4101\n"),
        Vector(true),
        "#!/usr/bin/env bash\n",
        "rwx------"
      )
    }

    test("closed removes this process's entry, once; serving again names it anew") {
      val dir = fresh()
      val served = LocalListening.serving(dir, "127.0.0.1", 4103, "")
      val closed = Vector(LocalListening.closed(dir), LocalListening.closed(dir))
      val gone = listed(dir)
      val again = LocalListening.serving(dir, "127.0.0.1", 4104, "")
      (served, closed, gone, again, listed(dir).map(_._2)) ==>
        (Right(()), Vector(Right(()), Right(())), Vector(), Right(()), Vector("127.0.0.1:4104\n"))
    }
    test("a dead process's address is swept") {
      val dir = fresh()
      val listening = Files.createDirectories(dir.resolve("listening"))
      Files.writeString(listening.resolve("1-1-0"), "127.0.0.1:9\n")
      val served = LocalListening.serving(dir, "127.0.0.1", 4102, "")
      (served, listed(dir).map(_._2)) ==> (Right(()), Vector("127.0.0.1:4102\n"))
    }

    test("the token is made once, this user's alone") {
      val dir = Files.createDirectories(fresh())
      val first = LocalListening.token(dir)
      val second = LocalListening.token(dir)
      (
        first == second,
        first.map(_.length >= 32),
        first.map(_.forall(c => c.isLetterOrDigit || c == '-' || c == '_')),
        mode(dir.resolve("token"))
      ) ==> (true, Right(true), Right(true), "rw-------")
    }
  }
}
