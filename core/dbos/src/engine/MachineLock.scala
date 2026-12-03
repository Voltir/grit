package grit.dbos.engine

import java.nio.ByteBuffer
import java.nio.charset.StandardCharsets
import java.security.MessageDigest

import scala.concurrent.duration.FiniteDuration

import grit.core.host.MachineName
import grit.dbos.sql.DbConfig

/** Which process runs `machine`'s executor on one database: the one holding its lock, taken
  * through [[MachineLock.take]] and held on a connection of its own until [[close]]. It writes
  * no row.
  */
final class MachineLock private (lock: AdvisoryLock^) extends caps.SharedCapability, AutoCloseable {

  /** How often its holder checks it still holds it. */
  private[engine] val beat: FiniteDuration = lock.beat

  /** Whether the lock is still held: false once its connection has failed. */
  private[engine] def beatOnce(): Boolean = lock.beatOnce()

  def close(): Unit = lock.close()
}

object MachineLock {

  /** The lock of `machine` on the database `config` names. `HeldUnnamed` when another process
    * has it (a machine's lock writes no row); `Unreachable` when the database cannot be reached.
    */
  private[grit] def take(config: DbConfig, machine: MachineName): Either[NotTaken, MachineLock^] =
    AdvisoryLock.take(
      config,
      keyOf(machine),
      s"grit-lock-${MachineName.value(machine)}",
      EngineLock.Beat
    ) match {
      case Right(lock) => Right(new MachineLock(lock))
      case Left(why) => Left(why)
    }

  /** `machine`'s key: the first 8 bytes of the SHA-256 of `grit-machine:<name>`. */
  private[engine] def keyOf(machine: MachineName): Long =
    ByteBuffer
      .wrap(
        MessageDigest
          .getInstance("SHA-256")
          .digest(s"grit-machine:${MachineName.value(machine)}".getBytes(StandardCharsets.UTF_8))
      )
      .getLong()
}
