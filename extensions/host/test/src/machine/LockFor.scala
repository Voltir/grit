package grit.host.machine

import java.nio.ByteBuffer
import java.nio.channels.FileChannel
import java.nio.charset.StandardCharsets
import java.nio.file.{Path, StandardOpenOption}

/** A process of its own holding a lock on a file until it is killed: `<file> <text>`, the file
  * made holding `text`. It prints `held` once locked.
  */
object LockFor {

  def main(args: Array[String]): Unit = args.toList match {
    case file :: text :: Nil =>
      val channel =
        FileChannel.open(Path.of(file), StandardOpenOption.CREATE_NEW, StandardOpenOption.WRITE)
      val _ = channel.lock()
      val _ = channel.write(ByteBuffer.wrap(text.getBytes(StandardCharsets.UTF_8)))
      println("held")
      Thread.sleep(60000)
    case _ =>
      println("usage: <file> <text>")
      sys.exit(1)
  }
}
