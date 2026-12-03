package grit.projects.plugin

import grit.core.document.{DocLabel, DocWeight, DocumentTerms}
import grit.core.edge.{WatchFor, Watched}
import grit.core.id.{DocKey, PluginName}
import grit.core.period.Windows
import grit.core.plugin.{DocumentPosting, Documents, Plugin, PluginCommand}
import grit.core.visibility.Label
import grit.projects.artifact.ArtifactJson
import grit.projects.method.{Method, MethodRefusal, TransitionCheck}
import grit.projects.name.{MethodName, StateName}
import grit.std.either.Proven

/** The projects plugin (ADR 0049): projects held to versions of methods declared through
  * `project_declare`, kept under [[Projects.Terms]] and changed only by its commands, each of
  * which says what it does in its tool's description. Each write records its writer as the
  * artifact's `by`, and a claim its claimer; a claim keeps its artifact's brief for its holder as
  * a document of its own ([[grit.core.document.DocRef.brief]]), kept again by every command that
  * changes what the brief shows. Which commands a turn is offered is `turns`'s; who may make each
  * move, its method's.
  */
final class Projects private (
    checks: Vector[TransitionCheck],
    default: MethodName,
    turns: TurnCommands,
    methodsAt: Label,
    commandLine: Option[String]
) extends Plugin {
  val name: PluginName = Projects.Name
  val version: Int = 1
  override val documents: Option[Documents] = Some(Projects.Kept)
  override val commands: Vector[PluginCommand[?]] =
    new ProjectCommands(checks, default, turns, methodsAt, commandLine).all
}

object Projects {

  /** `projects`: the plugin's name, which keys its documents. */
  val Name: PluginName = PluginName.literal("projects")

  /** A superseded or withdrawn version kept for the raw window (`Windows.Default.retention`, 30
    * days): a window names a version by id only until its entries are purged, and one rebuilt
    * within it may lack the version, as [[DocumentTerms]] allows. History beyond it is
    * `keepLast`'s: the newest 20 versions of each live key kept whatever their age, so a
    * withdrawn key's history lasts the raw window alone. At most 20,000 current documents, a
    * write of a new key past them refused.
    */
  val Terms: DocumentTerms =
    // The raw window is a minute or more, 20,000 at least 1 and 20 at least 0: DocumentTerms.of
    // takes them.
    Proven.right(
      DocumentTerms.of(
        DocLabel.literal("project artifacts"),
        DocWeight.Unscaled,
        Windows.Default.retention,
        bound = 20_000,
        keepLast = 20,
        full = DocumentTerms.Full.Refuse
      )
    )

  /** The words `project_declare`'s answer holds when the version it was given is declared
    * already under the same digest, and so it kept nothing; no other answer of it holds them.
    */
  val DeclaredAlready: String = "declared already, under the same digest; nothing changed"

  /** What `project_rekey`'s survey answers, whole, when no project it reads is left to re-key. */
  val NothingToRekey: String = "No project is left to re-key."

  /** What a write refused past `bound` current documents answers. */
  def full(bound: Int): String =
    s"this deployment keeps at most $bound project documents and holds that many already, " +
      "so nothing was kept"

  /** The plugin over these compiled checks; its methods are those declared through
    * `project_declare`, new projects under the latest version of `default`. Method versions are
    * kept and read at `methodsAt` alone: give a label every caller of its commands reads. A
    * declaration from a room that writes at another label
    * is refused; a caller who cannot read `methodsAt` finds no method declared. `commandLine` is
    * how a person runs one of its commands themselves, the command's name and its JSON arguments
    * following (`bin/kalandra`); a claim's brief names it where it tells how to move the claim to
    * another session, and without one names the command alone.
    */
  def of(
      checks: Vector[TransitionCheck],
      default: MethodName,
      turns: TurnCommands = TurnCommands.Shipped,
      methodsAt: Label = Label.Public,
      commandLine: Option[String] = None
  ): Either[MethodRefusal.CheckTwice, Projects] =
    Method
      .checksTwice(checks)
      .headOption
      .toLeft(new Projects(checks, default, turns, methodsAt, commandLine))

  /** A watch for the artifact kept under `stored` to be in one of `states`, or why not: no
    * states. `stored` is the key it was first kept under: its id for an artifact made with one,
    * its name before for one a re-key gave an id; a watch under any other key never fires.
    */
  def reaching(stored: DocKey, states: Set[StateName]): Either[String, WatchFor.Holding] =
    WatchFor.Holding.of(Name, stored, states.map(ArtifactJson.stateRef))

  /** The states a watch from [[reaching]] was met in: those of its refs that name one. */
  def reached(held: Watched.Held): Set[StateName] = held.refs.flatMap(ArtifactJson.stateOf)

  private object Kept extends Documents {
    val terms: DocumentTerms = Terms
    val posting: Option[DocumentPosting] = None
  }
}
