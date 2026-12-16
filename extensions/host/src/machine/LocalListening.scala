package grit.host.machine

import java.io.IOException
import java.nio.ByteBuffer
import java.nio.channels.FileChannel
import java.nio.charset.StandardCharsets.UTF_8
import java.nio.file.attribute.PosixFilePermissions
import java.nio.file.{
  FileAlreadyExistsException,
  Files,
  Path,
  StandardCopyOption,
  StandardOpenOption
}
import java.security.SecureRandom
import java.util.concurrent.ConcurrentHashMap

import scala.jdk.CollectionConverters.*

import grit.host.checkout.LocalTree

/** How a build started outside grit finds the machine listeners of an admissions directory
  * ([[LocalAdmissions]]'s): `token`, the credential they take, `listening/`, an entry per live
  * listener holding its `host:port`, and `grit`, the client that reads them.
  */
object LocalListening {

  /** `dir`'s token, made when absent: 43 random URL-safe characters, readable by this user
    * alone; why not, naming the file.
    */
  def token(dir: Path): Either[String, String] = {
    val file = dir.resolve(Token)
    checked(file) {
      if (!Files.exists(file)) {
        val random = new SecureRandom()
        val text = Vector.fill(43)(Alphabet.charAt(random.nextInt(Alphabet.length))).mkString
        val made = Files.createTempFile(dir, s".${LocalTree.ownPrefix}", "", Private)
        try {
          Files.writeString(made, text)
          // A link is made only where no file is, so a token another process made first stays.
          try { val _ = Files.createLink(file, made) }
          catch { case _: FileAlreadyExistsException => () }
        } finally Files.deleteIfExists(made)
      }
      Files.readString(file).trim
    }.flatMap(t => Either.cond(t.length >= 32, t, s"`$file` holds under 32 characters"))
  }

  /** This process's listener at `host:port` named in `dir`'s `listening/`, in place of the one it
    * named before, held until [[closed]] or the process ends; every entry no process holds is
    * swept; and `client` written as `dir/grit`, executable by this user alone. Why not, naming the
    * file.
    */
  def serving(dir: Path, host: String, port: Int, client: String): Either[String, Unit] = {
    val listening = dir.resolve(Listening)
    val address = (if (host.contains(':')) s"[$host]:$port" else s"$host:$port") + "\n"
    for {
      _ <- checked(listening)(Files.createDirectories(listening, LocalTree.OwnerOnly))
      _ <- checked(listening)(swept(listening))
      _ <- checked(listening)(entered(listening, address))
      _ <- checked(dir.resolve(Client)) {
        val made = Files.createTempFile(dir, s".${LocalTree.ownPrefix}", "", Runs)
        try {
          Files.writeString(made, client)
          Files.move(made, dir.resolve(Client), StandardCopyOption.REPLACE_EXISTING)
        } finally Files.deleteIfExists(made)
      }
    } yield ()
  }

  /** This process's entry in `dir`'s `listening/` removed, so no client finds a listener that
    * has closed; nothing when it has none. Why not, naming the file.
    */
  def closed(dir: Path): Either[String, Unit] = {
    val listening = dir.resolve(Listening)
    checked(listening)(Own.synchronized {
      Option(Own.remove(listening)).foreach { channel =>
        // Deleted while still locked, so no sweep meanwhile takes it for another's.
        try { val _ = Files.deleteIfExists(listening.resolve(s"${LocalTree.ownPrefix}0")) }
        finally channel.close()
      }
    })
  }

  private val Token = "token"
  private val Alphabet =
    "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789-_"
  private val Listening = "listening"
  private val Client = "grit"
  private val Private =
    PosixFilePermissions.asFileAttribute(PosixFilePermissions.fromString("rw-------"))
  private val Runs =
    PosixFilePermissions.asFileAttribute(PosixFilePermissions.fromString("rwx------"))

  /** This process's entry of each `listening/` directory, its channel locked and closed only by
    * `closed` (closing any channel on a file lets go of this process's lock on it).
    */
  private val Own: ConcurrentHashMap[Path, FileChannel] = new ConcurrentHashMap()

  /** Every other process's entry no process holds, deleted; a dot file is one being made. */
  private def swept(listening: Path): Unit = {
    val names = Files.list(listening)
    try
      names.iterator.asScala
        .filter { p =>
          val name = p.getFileName.toString
          !name.startsWith(".") && !name.startsWith(LocalTree.ownPrefix)
        }
        .foreach(p => if (LocalTree.unheld(p)) { val _ = Files.deleteIfExists(p) })
    finally names.close()
  }

  /** `address` written to this process's entry: through its held channel once made, else made
    * locked under a dot name and renamed into place, so no sweep sees it unheld.
    */
  private def entered(listening: Path, address: String): Unit = Own.synchronized {
    val bytes = ByteBuffer.wrap(address.getBytes(UTF_8))
    Option(Own.get(listening)) match {
      case Some(channel) =>
        channel.truncate(0)
        val _ = channel.write(bytes, 0)
      case None =>
        val name = s"${LocalTree.ownPrefix}0"
        val made = listening.resolve(s".$name")
        val channel = FileChannel.open(
          made,
          java.util.Set.of(StandardOpenOption.CREATE_NEW, StandardOpenOption.WRITE),
          Private
        )
        if (channel.tryLock() == null) {
          channel.close()
          throw new IOException(s"`$made` is locked by another process")
        }
        val _ = channel.write(bytes)
        val _ = Files.move(made, listening.resolve(name))
        val _ = Own.put(listening, channel)
    }
  }

  /** `body`, or why not, naming `path`. */
  private def checked[A](path: Path)(body: => A): Either[String, A] =
    try Right(body)
    catch { case e: IOException => Left(s"`$path`: ${e.getClass.getSimpleName}: ${e.getMessage}") }
}
