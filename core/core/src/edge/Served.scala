package grit.core.edge

import java.time.Instant

import grit.core.admin.Administration
import grit.core.clock.Clock
import grit.core.files.Intake
import grit.core.host.MachineName
import grit.core.id.{AttesterName, EdgeName, PluginName}
import grit.core.inbox.Inbox
import grit.core.place.Place
import grit.core.review.{DocumentReview, Prompt, ReviewWord, Reviews, Verdict}
import grit.core.spend.Spending
import grit.core.store.{Jot, Principals, StoreError}
import grit.core.visibility.Compartment

/** What an edge is given to reach the engine (ADR 0002): the inbox it hands messages to and
  * reads turns from, the administration it runs a person's commands through, the joins it
  * records its bot's memberships through, the replies it awaits and what their turns spent
  * (`spending`, read alone), the messages it marks as being answered while their turns run,
  * the review prompts it posts and the labels their rater gives, where conversations happen
  * (`origins`, read alone), each plugin's documents put up for review (`documentReviews`),
  * `jot`, the short transactions it writes those in, `desks`, where it registers places it
  * hosts tools in, `attesting`, through which its source says who the accounts of the realms
  * its attester answers for are, `files`, the file area it keeps the files it fetches in
  * (ADR 0045), `commands`, the plugins' commands it runs (ADR 0053), `sessions`, where it
  * records the working sessions of the harness it serves (ADR 0050), `watch`, what it waits on in
  * the store for them (ADR 0051), and `spawns`, the coding runs it starts for them (ADR 0068).
  */
final case class EdgeStores(
    inbox: Inbox,
    administration: Administration,
    joins: Joins,
    principals: Principals,
    deliveries: Deliveries,
    spending: Spending,
    acknowledgements: Acknowledgements,
    reviews: Reviews[Prompt, Verdict],
    origins: Origins,
    documentReviews: PluginName -> Reviews[DocumentReview, ReviewWord],
    jot: Jot,
    desks: Desks^,
    attesting: Attesting^,
    files: Intake,
    commands: PluginCommands = PluginCommands.None,
    sessions: EdgeSessions = EdgeSessions.Refusing,
    watch: EdgeWatch = EdgeWatch.Refusing,
    spawns: EdgeSpawns = EdgeSpawns.Refusing
)

// Kept here by alias, not `export`: through an exported opaque type, a lambda's result is
// inferred as its underlying String (docs/capture-checking.md, "Traps").
type Variable = grit.core.secret.Variable
val Variable: grit.core.secret.Variable.type = grit.core.secret.Variable

/** Why an edge would not open, or stopped partway. None quotes a variable's value: each may be a secret. */
enum EdgeRefusal {

  /** `variable` is not set. */
  case Missing(variable: Variable)

  /** `variable` is set to something it cannot be; `why` says what it must be. */
  case Malformed(variable: Variable, why: String)

  /** The edge's service refused it, or could not be reached; `why` is its answer. */
  case Refused(why: String)

  /** The store or the service failed partway; what was done before it stays done. */
  case Failed(why: String)

  /** A line a person reads. */
  def message: String = this match {
    case Missing(v) => s"${Variable.value(v)} is not set"
    case Malformed(v, why) => s"${Variable.value(v)}: $why"
    case Refused(why) => why
    case Failed(why) => why
  }
}

object EdgeRefusal {

  /** The first of `needs` that `env` does not set, as [[EdgeRefusal.Missing]]. */
  def missing(needs: Vector[Variable], env: Map[String, String]): Option[EdgeRefusal] =
    needs.find(v => !env.contains(Variable.value(v))).map(Missing(_))
}

/** An edge a deployment serves beside its engine, as a plugin is one it posts to. */
trait ServedEdge {

  def name: EdgeName

  /** The environment variables [[open]] reads. The kit refuses to start, naming the first one
    * unset, before it opens the engine.
    */
  def needs: Vector[Variable]

  /** What its people can do with a tool call that asks first ([[ServedEdge.Asks]]). */
  def asks: ServedEdge.Asks

  /** Where it posts a deployment's review prompts, when it answers a review: the kit picks only
    * messages that place may receive ([[grit.core.review.ReviewStore.candidates]]).
    */
  def reviewsAt: Option[Place] = None

  /** What its replies show of the markdown the model writes, in grit's words: told to each
    * turn of a conversation whose edge it is ([[grit.core.store.Origin.edge]]). `None`, the
    * default, when it says nothing more than that its replies are rendered from markdown.
    */
  def renders: Option[String] = None

  /** The compartments it names, in a label it labels anything with. A deployment is refused
    * unless its visibility declares each.
    */
  def compartments: Vector[Compartment] = Vector.empty

  /** The attester it also is, when its source says who a realm's accounts are
    * ([[grit.core.identity.Vouching]]); none by default.
    */
  def attester: Option[AttesterName] = None

  /** The machines its credentials name. A deployment is refused unless it declares each. */
  def machines: Set[MachineName] = Set.empty

  /** Connects to the edge's service with `env`'s credentials and starts taking its messages
    * into `stores`, reading the time only from `clock`, and telling `log` what a person
    * running it may want to read.
    */
  def open(
      stores: EdgeStores^,
      env: Map[String, String],
      clock: Clock^,
      log: String => Unit
  ): Either[EdgeRefusal, ServedEdge.Open^{stores, clock, log, caps.any}]
}

object ServedEdge {

  /** What an edge does with a tool call that asks first. */
  enum Asks {

    /** Its people answer: it shows each open ask to its asker ([[Deliveries.asks]]) and sends their
      * answer ([[grit.core.inbox.Inbox.answer]]).
      */
    case Answered

    /** It holds conversations but shows no ask, so a call that asks first there waits until its
      * time runs out.
      */
    case Unanswered

    /** It holds no conversation, as a service's edge does, so no turn there asks anything; a run
      * with no one to ask is closed to asking by its acting instead ([[grit.core.act.Gates.Closed]]).
      */
    case Never
  }

  /** An edge while it is served. */
  trait Open {

    /** Posts the replies of the turns finished since the last call, and puts up or takes down
      * the marks of the messages being answered, where the edge marks them; how many turns it
      * delivered. `Left` when the store could not be read: the caller calls again later.
      */
    def deliver(): Either[StoreError, Int]

    /** One look at the due accounts of the realms its attester answers for, through its source
      * ([[Attesting.round]]); how many it recorded. The kit calls it every [[Attesting.Every]].
      * `Right(0)` by default, for an edge that attests nothing.
      */
    def attest(): Either[StoreError, Int] = Right(0)

    /** Stops taking messages and disconnects. Called once, last. */
    def close(): Unit
  }
}

/** What an edge would hear from one of its sources: `source`, as a person reads it (a
  * channel's name), `place`, the room its conversations are in
  * ([[grit.core.store.Origin.room]]), which decides the label they are heard at, and each
  * thread's messages as their lengths in characters, in the order they were said.
  */
final case class Unheard(source: String, place: Place, threads: Vector[Vector[Int]]) {

  def messages: Int = threads.map(_.size).sum
}

/** Work an edge does once over the stores before serving: hearing what was said while grit
  * was not listening.
  */
trait CatchUp {

  def name: EdgeName

  /** The environment variables [[open]] reads, as [[ServedEdge.needs]]. */
  def needs: Vector[Variable]

  /** The attester it also is, as [[ServedEdge.attester]]: its source answers
    * [[Attesting.before]] for each message it hears. None by default.
    */
  def attester: Option[AttesterName] = None

  /** Connects with `env`'s credentials and reads what was said before `clock`'s time now that
    * `stores` have not recorded, reading the time only from `clock`; nothing is heard until
    * [[CatchUp.Open.hear]].
    */
  def open(
      stores: EdgeStores^,
      env: Map[String, String],
      clock: Clock^,
      log: String => Unit
  ): Either[EdgeRefusal, CatchUp.Open^{stores, clock, log, caps.any}]
}

object CatchUp {

  /** A catch-up that has read what it would hear. */
  trait Open {

    /** When the span read starts. */
    def since: Instant

    /** What it would hear, one source at a time. */
    def unheard: Vector[Unheard]

    /** Hears all of [[unheard]], each message at the time it was said, and answers none. */
    def hear(): Either[EdgeRefusal, Unit]

    /** Disconnects. Called once, last. */
    def close(): Unit
  }
}
