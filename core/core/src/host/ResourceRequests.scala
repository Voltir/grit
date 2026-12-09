package grit.core.host

import grit.std.either.Proven

/** The first line whose words begin a command gives its request, or none; no line, none. */
final case class ResourceRequests private (
    lines: Vector[(Allowlist.Rule.Leading, Option[ResourceRequest])]
) extends caps.Pure {
  def requestOf(argv: Argv): Option[ResourceRequest] =
    lines.collectFirst { case (rule, request) if rule.permits(argv) => request }.flatten
}

object ResourceRequests {
  val Empty: ResourceRequests = new ResourceRequests(Vector.empty)

  /** `.grit/requests`. */
  // Two plain segments, neither `.env`: a path in normal form.
  val File: RelPath = Proven.right(RelPath.of(".grit/requests").left.map(_.message))

  /** `<capacity> <memory> <cpu> <program> [<arg>…]` or `none <program> [<arg>…]` lines; blank
    * lines and `#` comments skipped; why not, naming the line.
    */
  def read(text: String): Either[String, ResourceRequests] = {
    val read = text.linesIterator.zipWithIndex.toVector.collect {
      case (line, i) if line.trim.nonEmpty && !line.trim.startsWith("#") =>
        parsed(line.trim.split("\\s+").toList).left.map(why => s"line ${i + 1}: $why")
    }
    read.collectFirst { case Left(why) => why } match {
      case Some(why) => Left(why)
      case None => Right(new ResourceRequests(read.collect { case Right(line) => line }))
    }
  }

  private def parsed(
      words: List[String]
  ): Either[String, (Allowlist.Rule.Leading, Option[ResourceRequest])] = words match {
    case "none" :: program :: args =>
      Argv.of(program, args*).map(argv => (Allowlist.Rule.Leading(argv), None))
    case "none" :: Nil => Left("`none` names no command")
    case capacity :: memory :: cpu :: program :: args =>
      for {
        name <- CapacityName.of(capacity)
        amount <- Amount.of(memory, cpu)
        argv <- Argv.of(program, args*)
      } yield (Allowlist.Rule.Leading(argv), Some(ResourceRequest(name, amount)))
    case _ => Left("want `<capacity> <memory> <cpu> <program> [<arg>…]` or `none <program> […]`")
  }
}
