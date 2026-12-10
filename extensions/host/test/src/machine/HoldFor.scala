package grit.host.machine

import java.nio.file.Path

import scala.concurrent.duration.*

import grit.core.host.{Amount, CapacityHolder, CapacityName, ResourceRequest}
import grit.core.place.Place

/** A process of its own holding a request until it is killed: `<dir> <scope> <capacity> <memory>
  * <cpu> <place> <command>`. It prints `held` once admitted, or why not, and exits 1 then.
  */
object HoldFor {

  def main(args: Array[String]): Unit = args.toList match {
    case dir :: scope :: capacity :: memory :: cpu :: place :: command :: Nil =>
      val request = for {
        name <- CapacityName.of(capacity)
        amount <- Amount.of(memory, cpu)
        at <- Place.read(place)
      } yield (ResourceRequest(name, amount), CapacityHolder.of(command, at))
      val got = (request, LocalAdmissions.open(Path.of(dir), scope)) match {
        case (Right((asked, holder)), Right(admissions)) =>
          admissions
            .admitted(asked, holder, 5.seconds) { _ =>
              println("held")
              Thread.sleep(60000)
            }
            .left
            .map(_.message)
        case (Left(why), _) => Left(why)
        case (_, Left(why)) => Left(why)
      }
      got.left.foreach { why =>
        println(why)
        sys.exit(1)
      }
    case _ =>
      println("usage: <dir> <scope> <capacity> <memory> <cpu> <place> <command>")
      sys.exit(1)
  }
}
