package grit.host.machine

import java.io.{IOException, UncheckedIOException}
import java.nio.ByteBuffer
import java.nio.channels.{FileChannel, OverlappingFileLockException}
import java.nio.charset.StandardCharsets
import java.nio.file.attribute.{PosixFilePermission, PosixFilePermissions}
import java.nio.file.{Files, NoSuchFileException, Path, StandardCopyOption, StandardOpenOption}
import java.time.Instant
import java.util.concurrent.ConcurrentHashMap
import java.util.concurrent.atomic.{AtomicBoolean, AtomicLong, AtomicReference}

import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*

import grit.core.host.*
import grit.core.place.Place
import grit.host.checkout.{LocalMemory, LocalTree}

/** [[Admissions]] kept in a directory of this machine, shared by every process opening it: each
  * hold and waiter a file its process locks, freed when it is closed or its process ends.
  * Holders of another scope are `None`.
  */
final class LocalAdmissions private (
    dir: Path,
    real: Path,
    scope: String,
    allocatable: Allocatable
) extends Admissions
    with AutoCloseable {
  import LocalAdmissions.*

  // The directory, private to this class:
  // - `allocatable`: the machine's capacities, read by `open`;
  // - `lock`: locked for each check, which sweeps the entries no process holds, sums the rest,
  //   and admits, all under it;
  // - `w-<arrival>-<owner>` and `h-<arrival>-<owner>`: a waiter and a hold, each locked by its
  //   process while it lasts. `<arrival>` is 19 digits, one more than any live entry's when it
  //   was made; `<owner>` is the process's `LocalTree.ownPrefix` then a number. An admitted
  //   waiter is renamed from `w-` to `h-`, which keeps its lock. Its text, written once through
  //   its locked channel: the scope, the epoch millisecond it arrived, the capacity, the amount
  //   as `Amount.written` writes it, the holder's place, then its command.
  // Entries are made, renamed and swept only under `lock`, so none is seen before it is locked.
  // This process's own entries are never opened again (closing any channel on a file lets go of
  // the process's lock on it): they are skipped by name and known from `own`.

  /** Serializes this process's checks, which a file lock alone does not (one JVM, one lock). */
  private val monitor = new Object

  /** This process's entries by file name; replaced whole under `monitor`. */
  private val own = new AtomicReference(Map.empty[String, Own])

  private val made = new AtomicLong(0)

  private val shut = new AtomicBoolean(false)

  def admit(
      asked: ResourceRequest,
      holder: CapacityHolder,
      within: FiniteDuration
  ): Either[NotAdmitted, Admission^] = {
    val request = allocatable.cut(asked)
    monitor.synchronized {
      val started = System.nanoTime() // clock-check: a wait within this process, never kept
      checked(entered(request, holder)) match {
        case Left(why) => Left(NotAdmitted.Unavailable(why))
        case Right(waiter) =>
          awaited(waiter, request, started, within) match {
            case Waited.Held(name) =>
              val held = request
              Right(new Admission {
                val request: ResourceRequest = held
                def close(): Unit = released(name)
              })
            case Waited.ResourceLimit =>
              released(waiter)
              val waited = (System.nanoTime() - started).nanos // clock-check: as `started`
              checked(locked(standingOf).totals) match {
                case Right(totals) => Left(NotAdmitted.ResourceLimit(request, waited, totals))
                case Left(why) => Left(NotAdmitted.Unavailable(why))
              }
            case Waited.Failed(why) =>
              released(waiter)
              Left(NotAdmitted.Unavailable(why))
          }
      }
    }
  }

  def standing: Either[String, CapacityStanding] =
    monitor.synchronized(checked(locked(standingOf)))

  /** Frees every hold and waiter of this process, and lets `open` take its directory again. */
  def close(): Unit =
    if (shut.compareAndSet(false, true)) {
      monitor.synchronized {
        own.get.keys.foreach(released)
        monitor.notifyAll()
      }
      val _ = Open.remove(real)
    }

  /** A waiter's file for `request`, made and locked under the directory's lock: its name. */
  private def entered(request: ResourceRequest, holder: CapacityHolder): String = locked {
    entries =>
      val arrival = entries.map(_._2.arrival).maxOption.fold(0L)(_ + 1)
      val name = f"w-$arrival%019d-${LocalTree.ownPrefix}${made.getAndIncrement()}"
      val channel = FileChannel.open(
        dir.resolve(name),
        StandardOpenOption.CREATE_NEW,
        StandardOpenOption.WRITE
      )
      try {
        val _ = channel.lock()
        val since = Instant.now() // clock-check: a hold's start, shown as its age
        val text = Vector(
          scope,
          since.toEpochMilli.toString,
          CapacityName.value(request.capacity),
          Amount.written(request.amount),
          holder.at.written,
          holder.command.replace('\n', ' ')
        ).mkString("", "\n", "\n")
        val _ = channel.write(ByteBuffer.wrap(text.getBytes(StandardCharsets.UTF_8)))
        val hold = CapacityStanding.Hold(Some(holder), request, since)
        own.set(own.get + (name -> Own(Entry(arrival, held = false, hold), channel)))
        name
      } catch {
        case e: (IOException | UncheckedIOException | OverlappingFileLockException) =>
          channel.close()
          val _ = Files.deleteIfExists(dir.resolve(name))
          throw e
      }
  }

  /** `waiter` waited on until it is first and fits, `within` of `started` passes, or a check
    * fails. Polls every [[Poll]] for other processes, and wakes at once on this one's changes.
    */
  private def awaited(
      waiter: String,
      request: ResourceRequest,
      started: Long,
      within: FiniteDuration
  ): Waited = {
    var got: Option[Waited] = None
    while (got.isEmpty) {
      got =
        if (shut.get) Some(Waited.Failed(s"`$dir` is closed"))
        else
          checked(admitted(waiter, request)) match {
            case Left(why) => Some(Waited.Failed(why))
            case Right(Some(name)) => Some(Waited.Held(name))
            case Right(None) =>
              // clock-check: a wait within this process, never kept
              val left = within.toMillis - (System.nanoTime() - started) / 1000000
              if (left <= 0) Some(Waited.ResourceLimit)
              else
                try {
                  monitor.wait(left.min(Poll.toMillis))
                  None
                } catch {
                  case _: InterruptedException =>
                    Thread.currentThread().interrupt()
                    Some(Waited.Failed("interrupted while waiting to be admitted"))
                }
          }
    }
    got.getOrElse(Waited.ResourceLimit)
  }

  /** The hold's name when `waiter` is the first waiter and `request` fits beside every hold:
    * renamed to a hold under the directory's lock.
    */
  private def admitted(waiter: String, request: ResourceRequest): Option[String] = locked {
    entries =>
      val first = entries.find(!_._2.held).exists(_._1 == waiter)
      val holds = entries.collect { case (_, e) if e.held => e.hold.request }
      own.get.get(waiter).filter(_ => first && allocatable.fits(request, holds)).map { o =>
        val name = "h" + waiter.drop(1)
        val _ = Files.move(dir.resolve(waiter), dir.resolve(name), StandardCopyOption.ATOMIC_MOVE)
        own.set(own.get - waiter + (name -> o.copy(entry = o.entry.copy(held = true))))
        monitor.notifyAll()
        name
      }
  }

  /** `name`'s file deleted and its lock let go, if it is still this process's; once only. */
  private def released(name: String): Unit = monitor.synchronized {
    own.get.get(name).foreach { o =>
      own.set(own.get - name)
      try {
        val _ = Files.deleteIfExists(dir.resolve(name))
      } catch {
        // Its lock is let go below, so the next check by any process sweeps it.
        case _: IOException => ()
      } finally {
        try o.channel.close()
        catch { case _: IOException => () }
      }
      monitor.notifyAll()
    }
  }

  /** `body` of every live entry by name, in arrival order, under the directory's lock: each
    * entry no process holds swept first. Called under `monitor`.
    */
  private def locked[A](body: Vector[(String, Entry)] => A): A = {
    val channel =
      FileChannel.open(dir.resolve(Lock), StandardOpenOption.CREATE, StandardOpenOption.WRITE)
    try {
      val _ = channel.lock()
      body(entries())
    } finally channel.close()
  }

  private def entries(): Vector[(String, Entry)] = {
    val listing = Files.list(dir)
    val names =
      try listing.iterator.asScala.map(_.getFileName.toString).toVector
      finally listing.close()
    names
      .flatMap { name =>
        name match {
          case Named(kind, arrival, owner) =>
            if (owner.startsWith(LocalTree.ownPrefix)) own.get.get(name).map(o => name -> o.entry)
            else {
              val path = dir.resolve(name)
              if (LocalTree.unheld(path)) {
                val _ = Files.deleteIfExists(path)
                None
              } else read(path).map(hold => name -> Entry(arrival.toLong, kind == "h", hold))
            }
          case _ => None
        }
      }
      .sortBy(_._2.arrival)
  }

  /** Another process's held entry as its text gives it; `None` when it is gone. Throws an
    * `IOException` when it cannot be read or its text is not an entry's, so the check fails
    * rather than leave a held entry out of the sum and the queue.
    */
  private def read(path: Path): Option[CapacityStanding.Hold] = {
    val lines =
      try Some(Files.readAllLines(path, StandardCharsets.UTF_8).asScala.toVector)
      catch { case _: NoSuchFileException => None }
    lines.map { text =>
      val hold = text match {
        case theirs +: since +: capacity +: amount +: place +: command +: _ =>
          for {
            c <- CapacityName.of(capacity).toOption
            a <- amount.split(' ').toList match {
              case memory :: cpu :: Nil => Amount.of(memory, cpu).toOption
              case _ => None
            }
            at <- since.toLongOption.map(Instant.ofEpochMilli)
          } yield CapacityStanding.Hold(
            Option
              .when(theirs == scope)(())
              .flatMap(_ => Place.read(place).toOption)
              .map(CapacityHolder.of(command, _)),
            ResourceRequest(c, a),
            at
          )
        case _ => None
      }
      hold.getOrElse(throw new IOException(s"`$path` is held, but its text is not an entry's"))
    }
  }

  private def standingOf(entries: Vector[(String, Entry)]): CapacityStanding = {
    val (held, waiting) = entries.map(_._2).partition(_.held)
    CapacityStanding(allocatable, held.map(_.hold), waiting.map(_.hold))
  }

  /** `body`, or why not, naming the directory. */
  private def checked[A](body: => A): Either[String, A] =
    try Right(body)
    catch {
      case e: (IOException | UncheckedIOException | SecurityException |
            OverlappingFileLockException) =>
        Left(s"`$dir` cannot be used: $e")
    }
}

object LocalAdmissions {

  /** What a machine with no `allocatable` file keeps beside admitted runs: 5Gi and 2000m, for
    * the OS, a session, the compose Postgres, `serve` and one idle daemon.
    */
  val Reserve: Amount = Amount.clamped(5120, 2000)

  /** 1 second. */
  val Poll: FiniteDuration = 1.second

  /** `dir`, made this user's alone when absent; its capacities from `dir/allocatable`
    * ([[Allocatable.read]]), else this machine's `MemTotal` and cores less [[Reserve]], with no
    * caps; `scope` the database URL, whose holders it names. Why not: a bad `allocatable`, a
    * `dir` of another user's or open to others, or one already open in this process.
    */
  def open(dir: Path, scope: String): Either[String, LocalAdmissions^] =
    try {
      if (!Files.exists(dir)) {
        val _ = Files.createDirectories(dir, LocalTree.OwnerOnly)
      }
      val real = dir.toRealPath()
      val perms = Files.getPosixFilePermissions(real).asScala.toSet
      val others = perms -- Set(
        PosixFilePermission.OWNER_READ,
        PosixFilePermission.OWNER_WRITE,
        PosixFilePermission.OWNER_EXECUTE
      )
      if (Files.getOwner(real).getName != System.getProperty("user.name"))
        Left(s"`$dir` belongs to another user")
      else if (others.nonEmpty)
        Left(
          s"`$dir` is open to others (${PosixFilePermissions.toString(perms.asJava)}): " +
            "make it this user's alone (chmod 700)"
        )
      else
        capacities(dir) match {
          case Left(why) => Left(why)
          case Right(_) if !Open.add(real) => Left(s"`$dir` is already open in this process")
          case Right(allocatable) => Right(new LocalAdmissions(dir, real, scope, allocatable))
        }
    } catch {
      case e: (IOException | UncheckedIOException | SecurityException) =>
        Left(s"`$dir` cannot be opened: $e")
    }

  private def capacities(dir: Path): Either[String, Allocatable] = {
    val file = dir.resolve(AllocatableFile)
    if (Files.exists(file)) Allocatable.read(Files.readString(file)).left.map(w => s"`$file`: $w")
    else
      LocalMemory.kilobytes(LocalMemory.Proc.resolve("meminfo"), "MemTotal:") match {
        case Some(kilobytes) =>
          val cores = Runtime.getRuntime.availableProcessors().toLong
          Allocatable.of(
            Amount.clamped(
              kilobytes / 1024 - Reserve.mebibytes,
              cores * 1000 - Reserve.millicores
            ),
            Map.empty
          )
        case None => Left(s"`${LocalMemory.Proc}/meminfo` gives no MemTotal")
      }
  }

  private val AllocatableFile = "allocatable"
  private val Lock = "lock"

  /** `<h|w>-<arrival>-<owner>`, an entry's file name. */
  private val Named = "([hw])-([0-9]{19})-(.+)".r

  /** The real paths of every directory open in this process. */
  private val Open: java.util.Set[Path] = ConcurrentHashMap.newKeySet[Path]()

  private final case class Entry(arrival: Long, held: Boolean, hold: CapacityStanding.Hold)

  private final case class Own(entry: Entry, channel: FileChannel)

  private enum Waited {
    case Held(name: String)
    case ResourceLimit
    case Failed(why: String)
  }
}
