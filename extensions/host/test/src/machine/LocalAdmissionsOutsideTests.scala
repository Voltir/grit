package grit.host.machine

import java.io.{BufferedReader, InputStreamReader}
import java.nio.file.attribute.PosixFilePermissions
import java.nio.file.{Files, Path}
import java.util.concurrent.{CompletableFuture, TimeUnit, TimeoutException}

import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*

import grit.core.host.{
  Allocatable,
  Amount,
  CapacityHolder,
  CapacityName,
  NotAdmitted,
  ResourceRequest
}
import grit.core.place.Place
import grit.host.checkout.LocalMemory
import grit.std.either.Proven

import utest.*

/** [[LocalAdmissions]] shared with another process, and the directories it refuses. */
object LocalAdmissionsOutsideTests extends TestSuite {

  private val scope = "postgresql://localhost:5432/grit_test"

  private def amount(memory: String, cpu: String): Amount = Proven.right(Amount.of(memory, cpu))

  private val machine: Allocatable = Proven.right(Allocatable.of(amount("4Gi", "4"), Map.empty))

  private val here = Proven.right(Place.read("fs:/work/a"))

  private def build(memory: String): ResourceRequest =
    ResourceRequest(Proven.right(CapacityName.of("build")), amount(memory, "1"))

  /** A fresh directory holding `machine`, not yet opened. */
  private def fresh(): Path = {
    val dir = Files.createTempDirectory("admissions").resolve("machine")
    LocalAdmissionsTests.written(dir, machine)
    dir
  }

  /** `body` of a child JVM holding 3Gi of `build` in `dir` for `scope`, once it says so; killed
    * after.
    */
  private def heldElsewhere[A](dir: Path, scope: String)(body: Process => A): A =
    child(
      "grit.host.machine.HoldFor",
      Vector(dir.toString, scope, "build", "3Gi", "1", here.written, "./mill __.compile")
    )(body)

  /** `body` of a child JVM running `main` with `args`, once it says `held`; killed after. */
  private def child[A](main: String, args: Vector[String])(body: Process => A): A = {
    val java = Path.of(System.getProperty("java.home"), "bin", "java").toString
    val process = new ProcessBuilder(
      (Vector(java, "-cp", System.getProperty("java.class.path"), main) ++ args).asJava
    ).redirectErrorStream(true).start()
    try {
      // Read on another thread so a child that never speaks fails the test within 30 s; the
      // `finally` kills it, which ends that read.
      val reader = new BufferedReader(new InputStreamReader(process.getInputStream))
      val first = CompletableFuture.supplyAsync(() => reader.readLine())
      val said =
        try first.get(30, TimeUnit.SECONDS)
        catch {
          case _: TimeoutException =>
            throw new _root_.java.lang.AssertionError(s"the child $main said nothing within 30 s")
        }
      assert(said == "held")
      body(process)
    } finally {
      val _ = process.destroyForcibly().waitFor()
    }
  }

  private def opened(dir: Path, scope: String): LocalAdmissions^ =
    LocalAdmissions.open(dir, scope) match {
      case Right(admissions) => admissions
      case Left(why) => throw new IllegalStateException(why)
    }

  /** Why `opened` was refused, closing it if it was not. */
  private def refusal(opened: Either[String, LocalAdmissions^]): Either[String, Unit] =
    opened match {
      case Right(admissions) => Right(admissions.close())
      case Left(why) => Left(why)
    }

  val tests = Tests {
    test("another process's hold counts; killed -9, it is freed at the next check") {
      val dir = fresh()
      val admissions = opened(dir, scope)
      try {
        heldElsewhere(dir, scope) { child =>
          val counted = admissions.standing.map(_.held.map(h => (h.holder, h.request)))
          val refused =
            admissions.admitted(build("2Gi"), CapacityHolder.of("b", here), 100.millis)(_ => ())
          val _ = child.destroyForcibly().waitFor()
          val freed =
            admissions.admitted(build("2Gi"), CapacityHolder.of("b", here), 100.millis)(_ => ())
          val limit = refused match {
            case Left(NotAdmitted.ResourceLimit(request, _, totals)) =>
              Right((request, totals.held, totals.all))
            case other => Left(other)
          }
          (counted, limit, freed) ==> (
            Right(Vector((Some(CapacityHolder.of("./mill __.compile", here)), build("3Gi")))),
            Right(
              (build("2Gi"), Map(build("3Gi").capacity -> amount("3Gi", "1")), amount("3Gi", "1"))
            ),
            Right(())
          )
        }
      } finally admissions.close()
    }
    test("another scope's holder is None") {
      val dir = fresh()
      val admissions = opened(dir, scope)
      try {
        heldElsewhere(dir, "postgresql://localhost:5432/grit_other") { _ =>
          admissions.standing.map(_.held.map(h => (h.holder, h.request))) ==>
            Right(Vector((None, build("3Gi"))))
        }
      } finally admissions.close()
    }
    test("a held entry whose text is not an entry's is Unavailable, never dropped from the sum") {
      val dir = fresh()
      val admissions = opened(dir, scope)
      try {
        val file = dir.resolve("h-0000000000000000000-1-1-0")
        child("grit.host.machine.LockFor", Vector(file.toString, "garbage\n")) { _ =>
          admissions.admitted(build("1Gi"), CapacityHolder.of("b", here), 100.millis)(_ =>
            ()
          ) match {
            case Left(NotAdmitted.Unavailable(why)) => assert(why.contains(file.toString))
            case other => other ==> Left("Unavailable")
          }
        }
      } finally admissions.close()
    }
    test("a dir others may enter is refused") {
      val dir = fresh()
      val _ = Files.setPosixFilePermissions(dir, PosixFilePermissions.fromString("rwx--x--x"))
      refusal(LocalAdmissions.open(dir, scope)) ==>
        Left(s"`$dir` is open to others (rwx--x--x): make it this user's alone (chmod 700)")
    }
    test("a second open of one dir in this JVM is refused") {
      val dir = fresh()
      val first = opened(dir, scope)
      try {
        refusal(LocalAdmissions.open(dir, scope)) ==>
          Left(s"`$dir` is already open in this process")
      } finally first.close()
    }
    test("a dir closed in this JVM may be opened again") {
      val dir = fresh()
      opened(dir, scope).close()
      val again = opened(dir, scope)
      again.close()
    }
    test("a dir with no allocatable file holds this machine less 5Gi and 2000m") {
      val dir = fresh()
      Files.delete(dir.resolve("allocatable"))
      val kilobytes = Proven.right(
        LocalMemory.kilobytes(LocalMemory.Proc.resolve("meminfo"), "MemTotal:").toRight("none")
      )
      val cores = Runtime.getRuntime.availableProcessors().toLong
      val admissions = opened(dir, scope)
      try {
        admissions.standing.map(_.allocatable.total) ==>
          Right(Amount.clamped(kilobytes / 1024 - 5120, cores * 1000 - 2000))
      } finally admissions.close()
    }
    test("an unwritable dir is Unavailable, naming it") {
      val dir = fresh()
      val _ = Files.setPosixFilePermissions(dir, PosixFilePermissions.fromString("r-x------"))
      val admissions = opened(dir, scope)
      try {
        admissions.admitted(build("1Gi"), CapacityHolder.of("b", here), 100.millis)(_ => ()) match {
          case Left(NotAdmitted.Unavailable(why)) => assert(why.contains(s"`$dir`"))
          case other => other ==> Left("Unavailable")
        }
      } finally {
        admissions.close()
        val _ = Files.setPosixFilePermissions(dir, PosixFilePermissions.fromString("rwx------"))
      }
    }
  }
}
