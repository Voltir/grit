package grit.mcp.drive

import grit.core.edge.{EdgeRefusal, ServedEdge}
import grit.edge.desk.PlaceFragments
import grit.mcp.client.Credential
import grit.mcp.google.{GoogleEdge, GoogleRest}

/** An edge serving Drive's files at its service's place (ADR 0017). */
object DriveEdge {

  /** What the model is told of Drive at its place: the Place layer [[serving]] advertises by
    * default.
    */
  val Instructions: String =
    "You can list the shared drives, or what is directly in one folder or shared drive; " +
      "search Drive files by the words in them; and read one file by its id: " +
      "a Doc, a Sheet or a text file whole, and a PDF, a Word file, an Excel file or a Slides " +
      "deck a part at a time, starting with its outline. " +
      "Files in folders that no one has labelled yet are not shown, so a folder may look " +
      "empty when it isn't. If someone asks about such a folder, tell them an administrator " +
      s"can open it to you by typing ${DriveItems.Opening}: the link Drive shows for the " +
      "folder, or the folder's id from a list or a search."

  /** The edge named for `reading`'s service, serving [[DriveTools.List]], [[DriveTools.Search]]
    * and [[DriveTools.Read]] there over Drive's API at `api`, and the Slides API at `slides`,
    * with `credential`'s tokens, read as `reading` says, with `instructions` as the place's
    * Place layer, opened as [[GoogleEdge.serving]] says; or why not: `instructions` blank, or
    * `api` or `slides` not an absolute URL. Its [[DriveTools]] read PDFs, Word and Excel files
    * from the file area its stores give it ([[grit.core.edge.EdgeStores.files]]), with the
    * formats that area reads with, logging what they say of each run. Opening it searches Drive
    * once, and is refused when Drive does not take its token, cannot be reached, is busy or
    * answers what cannot be read.
    */
  def serving(
      credential: Credential,
      reading: DriveReading,
      instructions: String = Instructions,
      api: String = DriveRest.Api,
      slides: String = DriveRest.Slides
  ): Either[String, ServedEdge] =
    for {
      at <- GoogleRest.base("Drive's API", api)
      decks <- GoogleRest.base("The Slides API", slides)
      declared <- PlaceFragments.declared(reading.service.place, instructions)
    } yield GoogleEdge.serving(
      DriveRest.Name,
      credential,
      reading.service,
      DriveTools.Offered,
      declared
    ) { (authorizer, _, clock, stores) =>
      val rest: DriveRest^{clock} = new DriveRest(at, decks, authorizer, clock)
      rest.reachable() match {
        case Left(DriveError.Google(failure)) => Left(failure)
        case Left(own) =>
          Left(
            EdgeRefusal.Refused(own.logged.getOrElse(s"Drive could not be read: ${own.message}"))
          )
        case Right(()) => Right(new DriveTools(clock, rest, reading, stores.files))
      }
    }
}
