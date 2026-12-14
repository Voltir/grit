package grit.kit.deployment

import java.time.Instant

import scala.concurrent.duration.{DurationInt, FiniteDuration}

import grit.core.agent.{Subagent, Subagents}
import grit.core.allot.EffortRouting
import grit.core.document.{DocRef, Document, DocumentSearch, DocumentShelf, DocumentVersion}
import grit.core.edge.ServedEdge
import grit.core.files.{FileArea, Formats}
import grit.core.host.{Allowlist, Argv, MachineName, Machines, Sources}
import grit.core.id.{
  AgentType,
  AttesterName,
  CorpusName,
  Declarer,
  DocKey,
  EdgeName,
  JobName,
  PluginName,
  QuestionName,
  ScheduleId,
  ShadowName
}
import grit.core.identity.{Identities, Realm}
import grit.core.job.{Declared, DreamingJob, Jobs, KeepingJob, NotOwn, Owned, PlainJob}
import grit.core.message.Tokens
import grit.core.model.Policy
import grit.core.need.{PluginDocs, PluginReads, Unneeded}
import grit.core.period.LifecycleSettings
import grit.core.persona.Persona
import grit.core.place.{Place, Reaches, Repository, Service, WorksIn}
import grit.core.plugin.{KeepingCommand, Plugin}
import grit.core.recipe.{Offering, TurnRecipe}
import grit.core.review.Reviewing
import grit.core.speech.{Limits, Speaking}
import grit.core.spend.Budget
import grit.core.store.{StoreError, Tx}
import grit.core.tool.{Tool, ToolName}
import grit.core.triage.{Bound, Corpora, Earning, Gate, Reading}
import grit.core.visibility.{Compartment, Integrity, Label, Visibility}
import grit.lifecycle.shadow.ShadowVariant
import grit.lifecycle.triage.TriageQuestions
import grit.models.JevClassifier
import grit.std.collect.Collect.firstRepeat
import grit.std.either.Proven
import grit.std.either.Traversal.sequence
import grit.tools.{Coding, Names, SourceTools}
import grit.turn.{Turn, TurnLoop, TurnVerdict}

/** What every turn's model is offered, at every place, in at most `rounds` model calls. */
final case class Offer(tools: Offered, rounds: TurnLoop.Rounds)

/** Which of the coding and operator tools a turn's model is offered. grit's own tools (`about`
  * and its kin, `TurnTooling.conversing`, as the recipe's briefing says) and the administering
  * tools (`Administering`) are offered whichever it is, where the turn offers them
  * (`TurnTooling.administering`).
  */
enum Offered {

  /** `read`, `list` and `search` (`Coding.readOnly`): none of these asks first. */
  case Read

  /** Those and `write`, `edit` and `run` (`Coding`), `propose_model_setting` (`Tuning`) and
    * `probe_pair` (`Probes`), each of which asks first; the last two only in a TUI session
    * (`Audience.operator`).
    */
  case All

  /** `read`, `list` and `search`, `write`, `edit` and `run` as `allowlist` permits, `tail` and
    * `stop` (`Coding.allowlisted`): none asks first, so a run nobody watches may offer it (ADR
    * 0055).
    */
  case Allowlisted(allowlist: Allowlist)

  /** The coding tools this offer hosts, as the engine offers them and its local edge advertises
    * them.
    */
  def hosted: Vector[Tool.Offered] = this match {
    case Read => Coding.readOnlyHosted
    case All => Coding.hosted
    case Allowlisted(allowlist) => Coding.allowlistedHosted(allowlist)
  }
}

object Offered {

  /** 30 minutes: the longest a command the reference allowlist starts may run, long enough for a
    * whole check of a repository the size of grit's.
    */
  val ReferenceLongest: FiniteDuration = 30.minutes

  /** Scala's sources as scout reads them, where the reference deployment serves scout:
    * `scout_show`, `scout_tests` and `scout_file` for a read of a file, `scout_uses` and
    * `scout_find` for a search.
    */
  val ReferenceSources: SourceTools =
    // Neither tool list is blank.
    Proven.right(
      SourceTools.of(
        Sources.Scala,
        "`scout_show` for a definition by name (its body with `body`), `scout_tests` for a test " +
          "suite or one test by the start of its name, or `scout_file` for a file's imports and " +
          "layout",
        "`scout_uses` for every use of a definition, or `scout_find` for a definition by part " +
          "of its name"
      )
    )

  /** The reference deployment's allowlist: git's `status`, `diff`, `log`, `show`, `add`,
    * `commit`, `stash` and `restore`, `git checkout --` with the files to restore, the shell's
    * reads `ls`, `cat`, `head`, `tail`, `wc`, `grep`, `find` and `diff`, `sed -n` with what to
    * print, and `./mill` and `scripts/check`, each with any further arguments, for at most
    * [[ReferenceLongest]]. No interpreter, `rg` (not on every machine), `git reset`, `push` or
    * branch checkout. A listed build runs the checkout's code (ADR 0055); the two builds are
    * cleared, unasked, by the machine guard, which holds the rest to the checkout (ADR 0069).
    */
  val ReferenceAllowlist: Allowlist = {
    def leading(program: String, args: String*): Either[String, Allowlist.Rule] =
      Argv.of(program, args*).map(Allowlist.Rule.Leading(_))
    def following(what: String, program: String, args: String*): Either[String, Allowlist.Rule] =
      Argv.of(program, args*).map(Allowlist.Rule.Following(_, what))
    val reads = Vector(
      leading("git", "status"),
      leading("git", "diff"),
      leading("git", "log"),
      leading("git", "show"),
      leading("git", "add"),
      leading("git", "commit"),
      leading("git", "stash"),
      leading("git", "restore"),
      following("the files to restore", "git", "checkout", "--"),
      leading("ls"),
      leading("cat"),
      leading("head"),
      leading("tail"),
      leading("wc"),
      leading("grep"),
      leading("find"),
      leading("diff"),
      following("what to print, such as `10,40p`, then the files", "sed", "-n")
    )
    val builds = Vector(
      leading("./mill"),
      // Bare, it is the whole gate, lint's second build included: more than a coder's check.
      Argv
        .of("scripts/check")
        .map(Allowlist.Rule.Following(_, "the suites or modules to check"))
    )
    // Every argv above is a non-empty program without a NUL, ReferenceLongest is in bounds,
    // and the builds cleared are among the rules.
    Proven.right(for {
      r <- sequence(reads)
      b <- sequence(builds)
      list <- Allowlist.of(r ++ b, ReferenceLongest, b)
    } yield list)
  }
}

/** How a turn's window is assembled, within `window` estimated tokens. */
enum Assembly {

  /** The recent turns that fit in `tail`, then the earlier turns a written query recalls. */
  case Retrieval(window: Tokens, tail: Tokens)

  /** The recent turns that fit, and nothing else. */
  case Linear(window: Tokens)
}

/** Who places a message on its conversation's agenda, and how each quiet period is
  * asked whether anyone is waiting on it.
  */
enum Placer {

  /** By Jev; needs `JEV_API_KEY` ([[grit.kit.environment.Secrets]]). */
  case Jev

  /** By the stub classifier, for tests and the gate: no call is made. */
  case Stub

  /** By none, for `reason`: every message after a conversation's first stays where it is. */
  case Off(reason: String)
}

object Placer {

  /** The service Jev's states go to, `service:jev`: the party a deployment clears when its
    * placer is Jev.
    */
  val JevService: Service = JevClassifier.Service
}

/** A review a deployment declares ([[Deployment.of]]): `reviewing`; `gate`, the gate of the
  * question set its shadow asks, by which that shadow would draft; and `place`, where the one
  * edge that answers it posts its prompts ([[ServedEdge.reviewsAt]]).
  */
final case class ShadowReview private[deployment] (
    reviewing: Reviewing,
    gate: Gate,
    place: Place
)

/** What, beside its [[Visibility]], a deployment holds that names compartments. */
enum Requirer {

  /** The plugin `name`, by its [[Plugin.compartments]]. */
  case ByPlugin(name: PluginName)

  /** The edge `name`, by its [[ServedEdge.compartments]]. */
  case ByEdge(name: EdgeName)

  /** The declared schedule `id`, by its [[Declared.clearance]]. */
  case BySchedule(id: ScheduleId)

  /** As a person reads it in a refusal. */
  def written: String = this match {
    case ByPlugin(name) => s"the plugin ${PluginName.value(name)}"
    case ByEdge(name) => s"the edge ${EdgeName.value(name)}"
    case BySchedule(id) => s"the schedule ${ScheduleId.value(id)}'s clearance"
  }
}

/** Why [[Deployment.of]] refused. */
enum DeploymentRefusal {

  /** The offer asks a person first ([[Offered.All]]), and `edges` are `Unanswered`. */
  case AsksUnanswered(edges: Vector[EdgeName])

  /** Two edges are named `name`. */
  case EdgeRepeated(name: EdgeName)

  /** The sweep, `every`, is under a second. */
  case SweepTooOften(every: FiniteDuration)

  /** It speaks where it was not addressed, but places messages with no classifier, so no
    * draft could be judged: it would pay for drafts and never post one. `reason` says why it has
    * none.
    */
  case SpeaksUnjudged(reason: String)

  /** Speaking's gate reads `reading`, which live triage ([[Deployment.triage]]) does not
    * ask, so it would hold every message.
    */
  case SpeechUnread(reading: Reading)

  /** Speaking's placement gate ([[grit.core.speech.Limits.toRoom]]) reads `reading`, which
    * live triage does not ask, so no draft would ever go at a room's top level.
    */
  case PlacementUnread(reading: Reading)

  /** Live triage ([[Deployment.triage]]) does not ask [[Earning.Durable]] as a yes/no,
    * so every period it heard would earn a written closing: a build's mistake, refused for
    * every deployment of it.
    */
  case DurableUnasked

  /** Two shadows are named `name`. */
  case ShadowRepeated(name: ShadowName)

  /** Shadows are declared, but messages are placed with no classifier, so none could be asked:
    * each shadow asks the placer's classifier, Jev of the shadow's own model when it names one,
    * or the stub. `reason` says why there is none.
    */
  case ShadowsUnasked(reason: String)

  /** The review names `shadow`, which is not declared among the shadows, so no gate says
    * when it would draft.
    */
  case ReviewUngated(shadow: ShadowName)

  /** A review is declared, but speaking is off, so live triage's gate is never reached and no
    * message could be compared.
    */
  case ReviewUnspoken

  /** The recipe offers a service by a gate reading `reading`, which live triage
    * ([[Deployment.triage]]) does not ask with the deployment's corpora: the
    * gate would never act.
    */
  case RecipeUnread(reading: Reading)

  /** The recipe offers a service by source, but messages are placed with no classifier, and
    * live triage and a mention's weighing ask that one: every answer would be missing, and the
    * recipe would never act. `reason` says why there is none.
    */
  case RecipeUnweighed(reason: String)

  /** The recipe offers a service by source, but no corpus supplies one: no gate
    * would be read, and the recipe would never act.
    */
  case RecipeUnsourced

  /** `source` supplies `service`, which no `worksIn` or `reaches` link offers: offering by it
    * would gate nothing.
    */
  case OffersUnlinked(source: CorpusName, service: Service)

  /** The recipe draws a window of `budget` estimated tokens, wider than the assembly's
    * `window`: widening waits until a model's context can be checked against it.
    */
  case Widens(budget: Tokens, window: Tokens)

  /** Two plugins are named `name`: they would share one plugin's documents. */
  case PluginRepeated(name: PluginName)

  /** `plugin` needs `needed`, and no plugin of that name is among the deployment's, so its
    * documents would never be posted.
    */
  case PluginUnmet(plugin: PluginName, needed: PluginName)

  /** Two of the tools every turn may be offered, every plugin's and grit's own
    * ([[grit.tools.Names.all]] and the turn's `topic`), are named `name`.
    */
  case ToolRepeated(name: ToolName)

  /** A tool of `plugin` asks for `dependency`'s service, which `plugin` does not list in its
    * needs.
    */
  case ToolUnneeded(plugin: PluginName, dependency: PluginName)

  /** A tool of `plugin` books `job`, which is not among `plugin`'s jobs. */
  case JobUnowned(plugin: PluginName, job: JobName)

  /** `plugin`'s keeping or dreaming job `job` would keep documents `plugin` does not have. */
  case KeepsUnshelved(plugin: PluginName, job: JobName)

  /** A plugin's command is named `name`, as another command is or as one of the tools
    * [[ToolRepeated]] counts: an edge offers commands beside tools, by name alone.
    */
  case CommandRepeated(name: ToolName)

  /** `plugin`'s keeping command `name` would keep documents `plugin` does not have. */
  case CommandUnshelved(plugin: PluginName, name: ToolName)

  /** Two of the jobs, every plugin's and the deployment's own, are named `name`: a run names
    * its job by name alone.
    */
  case JobRepeated(name: JobName)

  /** Two declared schedules have the id `id`: two of one declarer's share a key. */
  case ScheduleRepeated(id: ScheduleId)

  /** The declared schedule `id` runs `job`, which is not the job of that name among the
    * deployment's (every plugin's and its own), so its runs would run another's code, or none.
    */
  case ScheduleJobless(id: ScheduleId, job: JobName)

  /** `plugin` declares a schedule of `job`, which is not among `plugin`'s jobs. */
  case ScheduleUnowned(plugin: PluginName, job: JobName)

  /** `by` names `compartment`, which the deployment's visibility does not declare. */
  case CompartmentUndeclared(by: Requirer, compartment: Compartment)

  /** A review is declared, and `edges` post review prompts ([[ServedEdge.reviewsAt]]): none, so
    * nothing picked would be posted, or more than one, so a prompt would be posted twice.
    */
  case ReviewUnposted(edges: Vector[EdgeName])

  /** Its identities trust `attester` for a realm, and no edge served is that attester
    * ([[ServedEdge.attester]]), so that realm's accounts would never be attested.
    */
  case AttesterUnserved(attester: AttesterName)

  /** Two edges served, `by` and `and`, say they are `attester`, so which one's source answers
    * for its realms would be a guess.
    */
  case AttesterTwice(attester: AttesterName, by: EdgeName, and: EdgeName)

  /** A group of its visibility names `realm`, which its identities trust no attester for, so
    * that group would hold none of the realm's full members, ever.
    */
  case RealmUnvouched(realm: Realm)

  /** `raw` is no [[DeploymentVersion]]. */
  case VersionMalformed(raw: String)

  /** Two of its repositories are `repository`: which clone its runs work in would be a guess. */
  case RepositoryRepeated(repository: Repository)

  /** The coding subagent type `agent` works in `repository`, and no clone of it is declared among
    * its repositories, so its child would have nothing to run its tools.
    */
  case CloneUndeclared(agent: AgentType, repository: Repository)

  /** `machine` is declared to hold `repository`, and no clone of it is declared among its
    * repositories, so no machine could serve it.
    */
  case HoldingUncloned(repository: Repository, machine: MachineName)

  /** The coding subagent types `agents` work in `repository` under different allowlists: the
    * repository's one edge runs one.
    */
  case AllowlistsDiffer(repository: Repository, agents: Vector[AgentType])

  /** An edge served is named `name`, as the kit names the edge serving one of its repositories
    * (`repository:{name}`).
    */
  case EdgeReserved(name: EdgeName)

  /** `repository` declares `compile` for its commits, which the allowlist hosting it does not
    * permit: its coding turns could never commit.
    */
  case CompileUnlisted(repository: Repository, compile: Argv)

  /** `repository` declares `compile` for its commits, which an outside rule of the allowlist
    * hosting it permits: its output would be run once and kept nowhere, below what a commit's
    * gate reads.
    */
  case CompileOutside(repository: Repository, compile: Argv)

  /** `repository` declares the shutdown `shutdown`, which no rule of the allowlist hosting it
    * clears: it runs a script in a copy the run may edit.
    */
  case ShutdownUncleared(repository: Repository, shutdown: Argv)

  /** `repository` declares the set-up `setUp`, which no allowlist of a coding subagent working in
    * it clears: it runs files a run may have written.
    */
  case SetUpUncleared(repository: Repository, setUp: Argv)

  /** `repository` declares the set-up `setUp`, but no coding subagent works in it, so no
    * allowlist clears it.
    */
  case SetUpUnhosted(repository: Repository, setUp: Argv)

  /** Its engine's machine, the machines holding its repositories and their run limits are
    * refused by [[Machines.of]], saying `why`.
    */
  case MachinesMisdeclared(why: String)

  /** `edge`'s credentials name `machine`, which the deployment does not declare: its holders and
    * places would name a machine no queue serves.
    */
  case MachineUndeclared(edge: EdgeName, machine: MachineName)

  def message: String = this match {
    case AsksUnanswered(edges) =>
      s"${edges.map(EdgeName.value).mkString(", ")} cannot answer a tool call that asks first, so the tools offered must be read's or an allowlist's"
    case EdgeRepeated(name) => s"two edges are named ${EdgeName.value(name)}"
    case SweepTooOften(every) => s"the sweep, every $every, must be at least a second apart"
    case SpeaksUnjudged(reason) =>
      s"speaking unprompted needs a classifier to judge each draft, and topics are off: $reason"
    case SpeechUnread(reading) =>
      s"speaking's gate reads $reading, which live triage does not ask, so it would hold every message"
    case PlacementUnread(reading) =>
      s"speaking's placement gate reads $reading, which live triage does not ask, so no draft would go at a channel's top level"
    case DurableUnasked =>
      s"live triage does not ask ${QuestionName.value(Earning.Durable)} as a yes/no, so every period it heard would earn a closing"
    case ShadowRepeated(name) => s"two shadows are named ${ShadowName.value(name)}"
    case ShadowsUnasked(reason) =>
      s"a shadow asks its question set of the topics' classifier, and topics are off: $reason"
    case ReviewUngated(shadow) =>
      s"the review names ${ShadowName.value(shadow)}, which is not a declared shadow"
    case ReviewUnspoken =>
      "a review compares a shadow's gate with live triage's, and speaking is off, so live's is never reached"
    case RecipeUnread(reading) =>
      s"the recipe offers a service by $reading, which live triage does not ask, so it would never act"
    case RecipeUnweighed(reason) =>
      s"the recipe offers a service by source, which needs a classifier to weigh each message, and topics are off: $reason"
    case RecipeUnsourced =>
      "the recipe offers a service by source, and no corpus supplies a service, so it would never act"
    case OffersUnlinked(source, service) =>
      s"${CorpusName.value(source)} supplies ${service.name}, which no worksIn or reaches link offers"
    case Widens(budget, window) =>
      s"the recipe draws a window of ${Tokens.value(budget)} tokens, wider than the assembly's ${Tokens.value(window)}"
    case PluginRepeated(name) => s"two plugins are named ${PluginName.value(name)}"
    case PluginUnmet(plugin, needed) =>
      s"${PluginName.value(plugin)} needs ${PluginName.value(needed)}, which is not among the plugins"
    case ToolRepeated(name) => s"two tools are named ${ToolName.value(name)}"
    case ToolUnneeded(plugin, dependency) =>
      s"a tool of ${PluginName.value(plugin)} asks for ${PluginName.value(dependency)}, which it does not list among its needs"
    case JobUnowned(plugin, job) =>
      s"a tool of ${PluginName.value(plugin)} books ${JobName.value(job)}, which is not among its jobs"
    case KeepsUnshelved(plugin, job) =>
      s"${PluginName.value(plugin)}'s job ${JobName.value(job)} keeps its documents, and it has none"
    case CommandRepeated(name) =>
      s"a command is named ${ToolName.value(name)}, as another command or a tool is"
    case CommandUnshelved(plugin, name) =>
      s"${PluginName.value(plugin)}'s command ${ToolName.value(name)} keeps its documents, and it has none"
    case JobRepeated(name) => s"two jobs are named ${JobName.value(name)}"
    case ScheduleRepeated(id) => s"two declared schedules are ${ScheduleId.value(id)}"
    case ScheduleJobless(id, job) =>
      s"the schedule ${ScheduleId.value(id)} runs ${JobName.value(job)}, which is not the deployment's job of that name"
    case ScheduleUnowned(plugin, job) =>
      s"${PluginName.value(plugin)} declares a schedule of ${JobName.value(job)}, which is not among its jobs"
    case CompartmentUndeclared(by, compartment) =>
      s"${by.written} names the compartment ${Compartment.name(compartment)}, which the deployment's visibility does not declare"
    case ReviewUnposted(edges) =>
      if (edges.isEmpty) "a review is declared, and no edge posts its prompts"
      else
        s"a review is declared, and ${edges.map(EdgeName.value).mkString(", ")} each post its prompts: one must"
    case AttesterUnserved(attester) =>
      s"the identities trust ${AttesterName.value(attester)} to attest a realm, and no edge served is ${AttesterName.value(attester)}"
    case AttesterTwice(attester, by, and) =>
      s"two edges served, ${EdgeName.value(by)} and ${EdgeName.value(and)}, say they are ${AttesterName.value(attester)}"
    case RealmUnvouched(realm) =>
      s"a group names the realm ${realm.namespace}:${realm.within}/, which the identities trust no attester for"
    case VersionMalformed(raw) =>
      s"the deployment's version '$raw' must be 1 to ${DeploymentVersion.Longest} letters, digits, '.' or '-'"
    case RepositoryRepeated(repository) =>
      s"two clones of the repository ${repository.name} are declared"
    case CloneUndeclared(agent, repository) =>
      s"the coding subagent ${AgentType.value(agent)} works in ${repository.name}, and no clone of it is declared"
    case HoldingUncloned(repository, machine) =>
      s"the machine ${MachineName.value(machine)} is declared to hold ${repository.name}, and no clone of it is declared"
    case AllowlistsDiffer(repository, agents) =>
      s"the coding subagents ${agents.map(AgentType.value).mkString(", ")} work in ${repository.name} under different allowlists"
    case EdgeReserved(name) =>
      s"an edge is named ${EdgeName.value(name)}, as grit names the edge serving a repository"
    case CompileUnlisted(repository, compile) =>
      s"the repository ${repository.name} declares the compile `${compile.written}`, which the allowlist its coding subagents run under does not permit"
    case CompileOutside(repository, compile) =>
      s"the repository ${repository.name} declares the compile `${compile.written}`, which an outside rule of the allowlist its coding subagents run under permits: a compile's output gates commits, so it may not come from outside the repository"
    case ShutdownUncleared(repository, shutdown) =>
      s"the repository ${repository.name} declares the shutdown `${shutdown.written}`, which the allowlist its coding subagents run under does not clear"
    case SetUpUncleared(repository, setUp) =>
      s"the repository ${repository.name} declares the set-up `${setUp.written}`, which no allowlist its coding subagents run under clears"
    case SetUpUnhosted(repository, setUp) =>
      s"the repository ${repository.name} declares the set-up `${setUp.written}`, but no coding subagent works in it, so no allowlist clears it"
    case MachinesMisdeclared(why) => why
    case MachineUndeclared(edge, machine) =>
      s"the credentials of the edge ${EdgeName.value(edge)} name the machine ${MachineName.value(machine)}, which the deployment does not declare"
  }
}

/** A deployment of grit, declared in code. Of its fields, those their names and types leave
  * open: `worksIn`, which conversations with no directory work in a service one of its edges
  * hosts; `reaches`, which conversations' addressed turns also reach one; `plugins`, those it
  * posts to; `policy`, the model policy its calls are made under, laid over by the model
  * settings the database keeps; `placer`, how messages are placed on the agenda; `speaking`,
  * whether and within what it speaks where it was not addressed (ADR 0022); `shadows`, the
  * variants of triage's question it records beside live triage; `knowledge`, the corpora its
  * shadows' question sets ask about, and its turns' offering by the services they supply;
  * `review`, the review of one of those it picks heard messages for; `recipe`, what shapes
  * each turn by what it answers; `persona`, the name its turns are told
  * ([[grit.turn.TurnPrompt.called]]) and `about` reports; `jobs` and `schedules`, those it
  * declares itself beside its plugins' (ADR 0029), and `allJobs` every job, its plugins' and
  * its own, by name, as its runs find them; `visibility`, who may see what (ADR 0030);
  * `identities`, the attester it trusts for each realm and the email domains it claims (ADR
  * 0071); `files`, how long its file area keeps a file and how much (ADR 0045); `formats`,
  * what every file kept there is read with, by an edge that puts it and by `file_read` alike
  * (ADR 0044); `repositories`, the clones its coding subagents work in, and `hosted`, those
  * a coding type works in, each on its machine; `machines`, which machine runs each
  * conversation's workflows. The database and the model's keys come from the environment
  * ([[grit.kit.environment.Secrets]]), and each edge's credentials from its own
  * [[ServedEdge.needs]].
  */
final case class Deployment private (
    edges: Vector[ServedEdge],
    worksIn: Vector[WorksIn],
    plugins: Vector[Plugin],
    policy: Policy,
    offer: Offer,
    assembly: Assembly,
    placer: Placer,
    lifecycle: LifecycleSettings,
    budget: Budget,
    effort: EffortRouting,
    speaking: Speaking,
    sweep: FiniteDuration,
    persona: Persona,
    reaches: Vector[Reaches],
    shadows: Vector[ShadowVariant],
    knowledge: Corpora,
    review: Option[ShadowReview],
    recipe: TurnRecipe,
    jobs: Vector[PlainJob[?]],
    schedules: Vector[Declared[?]],
    visibility: Visibility,
    identities: Identities,
    version: DeploymentVersion,
    allJobs: Jobs,
    files: FileArea.Bounds,
    formats: Formats,
    subagents: Subagents,
    repositories: Vector[RepositoryClone],
    hosted: Vector[Deployment.Hosted],
    machines: Machines
) {

  /** The application version this deployment's engines open under: grit's epoch and its
    * version. A workflow started under another is never resumed by them.
    */
  def runsUnder: String = Turn.under(DeploymentVersion.value(version))

  /** Every schedule declared, each with its declarer: each plugin's, then its own. */
  def declared: Vector[(Declarer, Declared[?])] = Deployment.declared(plugins, schedules)

  /** The set live triage asks for this deployment: [[TriageQuestions.shipped]] of its
    * persona.
    */
  def triage: TriageQuestions = TriageQuestions.shipped(persona)

  /** The repositories hosted on `machine`. */
  def hostedOn(machine: MachineName): Vector[Deployment.Hosted] = hosted.filter(_.on == machine)
}

object Deployment {

  /** The deployment of these; call it with named arguments. `lifecycle` is written over the
    * database's settings on every start, so a change made while grit runs (`/set`, SQL) holds
    * until the next start. What `speaking` spends is counted in `budget` as well as against its
    * own cap ([[grit.core.speech.Limits.spend]]). `machine` names the engine's machine, `holding`
    * the machine holding each repository it names (the engine's for the rest), each a repository
    * `repositories` declares a clone of, and `runs` how many runs each other machine takes at
    * once ([[Machines.of]]). Refused with the first [[DeploymentRefusal]] that holds.
    */
  def of(
      edges: Vector[ServedEdge] = Vector.empty,
      worksIn: Vector[WorksIn] = Vector.empty,
      plugins: Vector[Plugin],
      policy: Policy,
      offer: Offer,
      assembly: Assembly,
      placer: Placer,
      lifecycle: LifecycleSettings,
      budget: Budget,
      speaking: Speaking,
      sweep: FiniteDuration,
      persona: Persona,
      effort: EffortRouting = EffortRouting.Routed,
      reaches: Vector[Reaches] = Vector.empty,
      shadows: Vector[ShadowVariant] = Vector.empty,
      knowledge: Corpora = Corpora.Empty,
      review: Option[Reviewing] = None,
      recipe: TurnRecipe = TurnRecipe.Shipped,
      jobs: Vector[PlainJob[?]] = Vector.empty,
      schedules: Vector[Declared[?]] = Vector.empty,
      visibility: Visibility = Visibility.Shipped,
      identities: Identities = Identities.Shipped,
      version: DeploymentVersion = DeploymentVersion.First,
      files: FileArea.Bounds = FileArea.Bounds.Default,
      formats: Formats,
      subagents: Subagents = Subagents.empty,
      repositories: Vector[RepositoryClone] = Vector.empty,
      machine: MachineName = MachineName.Local,
      holding: Vector[(Repository, MachineName)] = Vector.empty,
      runs: Map[MachineName, Int] = Map.empty
  ): Either[DeploymentRefusal, Deployment] = {
    val names = edges.map(_.name)
    val unanswered = edges.filter(_.asks == ServedEdge.Asks.Unanswered).map(_.name)
    val live = TriageQuestions.shipped(persona)
    val pluginNames = plugins.map(_.name)
    // grit's own, then every plugin's: a name taken twice is the second one's to give up.
    val toolNames =
      Names.all ++ Vector(TurnVerdict.Name) ++ plugins.flatMap(_.tools.map(_.described.name))
    val commandNames = plugins.flatMap(_.commands.map(_.spec.name))
    for {
      _ <- firstRepeat(names).map(DeploymentRefusal.EdgeRepeated(_)).toLeft(())
      // One edge per attester: two would leave which source answers to chance.
      _ <- edges
        .flatMap(e => e.attester.map(_ -> e.name))
        .groupBy(_._1)
        .toVector
        .sortBy((a, _) => AttesterName.value(a))
        .collectFirst { case (a, Vector((_, by), (_, and), _*)) =>
          DeploymentRefusal.AttesterTwice(a, by, and)
        }
        .toLeft(())
      // A realm's accounts are attested only by the attester named for it: one not served, never.
      _ <- identities.vouchings
        .map(_.attester)
        .find(a => !edges.exists(_.attester.contains(a)))
        .map(DeploymentRefusal.AttesterUnserved(_))
        .toLeft(())
      // A group taking in a realm's full members holds only those its trusted attester attests.
      _ <- visibility.groups
        .flatMap(_.realms.toVector.sortBy(r => (r.namespace, r.within)))
        .find(!identities.realms.contains(_))
        .map(DeploymentRefusal.RealmUnvouched(_))
        .toLeft(())
      _ <- firstRepeat(pluginNames)
        .map(DeploymentRefusal.PluginRepeated(_))
        .toLeft(())
      _ <- plugins
        .flatMap(p =>
          p.needs
            .map(_.name)
            .filterNot(pluginNames.contains)
            .map(DeploymentRefusal.PluginUnmet(p.name, _))
        )
        .headOption
        .toLeft(())
      _ <- firstRepeat(toolNames)
        .map(DeploymentRefusal.ToolRepeated(_))
        .toLeft(())
      _ <- commandNames
        .find(n => (toolNames ++ commandNames).count(_ == n) > 1)
        .map(DeploymentRefusal.CommandRepeated(_))
        .toLeft(())
      // A keeping command keeps under its plugin's terms: with none, it would have nothing to keep.
      _ <- plugins
        .flatMap(p =>
          p.commands.collect {
            case k: KeepingCommand[?] if p.documents.isEmpty =>
              DeploymentRefusal.CommandUnshelved(p.name, k.spec.name)
          }
        )
        .headOption
        .toLeft(())
      // Binding reads no document (it holds no transaction), so binding over none decides
      // which tools ask for a plugin their own does not need, as the engine's start would.
      _ <- PluginBinding
        .bound(plugins, _ => Unread)
        .fold(
          {
            case u: Unneeded => Left(DeploymentRefusal.ToolUnneeded(u.plugin, u.dependency))
            case n: NotOwn => Left(DeploymentRefusal.JobUnowned(n.plugin, n.job))
          },
          _ => Right(())
        )
      // A keeping or dreaming job keeps under its plugin's terms: with none, it would have
      // nothing to keep.
      owned <- plugins
        .flatMap(p =>
          p.jobs.map {
            case j: PlainJob[?] => Right(Owned.Plugins(p.name, j))
            case k: KeepingJob[?] =>
              p.documents
                .map(d => Owned.Keeps(p.name, d.terms, k))
                .toRight(DeploymentRefusal.KeepsUnshelved(p.name, k.name))
            case k: DreamingJob[?] =>
              p.documents
                .map(d => Owned.Dreams(p.name, d.terms, k))
                .toRight(DeploymentRefusal.KeepsUnshelved(p.name, k.name))
          }
        )
        .foldLeft[Either[DeploymentRefusal, Vector[Owned]]](Right(Vector.empty))((acc, o) =>
          acc.flatMap(done => o.map(done :+ _))
        )
      all <- Jobs
        .of(owned ++ jobs.map(Owned.Deployments(_)))
        .left
        .map(DeploymentRefusal.JobRepeated(_))
      _ <- plugins
        .flatMap(p =>
          p.schedules
            .map(_.job.name)
            .filterNot(n => p.jobs.exists(_.name == n))
            .map(DeploymentRefusal.ScheduleUnowned(p.name, _))
        )
        .headOption
        .toLeft(())
      cleared = declared(plugins, schedules).map((by, s) => (s.id(by), s.clearance))
      _ <- undeclared(visibility, plugins, edges, cleared).toLeft(())
      ids = declared(plugins, schedules).map((by, s) => (s.id(by), s.job))
      _ <- firstRepeat(ids.map(_._1))
        .map(DeploymentRefusal.ScheduleRepeated(_))
        .toLeft(())
      // A run finds its job by name: a schedule holding another job of that name would have
      // its parameters read by code that did not write them.
      _ <- ids
        .collectFirst {
          case (id, job) if !all.named(job.name).map(_.job).contains(job) =>
            DeploymentRefusal.ScheduleJobless(id, job.name)
        }
        .toLeft(())
      _ <- Either.cond(
        offer.tools != Offered.All || unanswered.isEmpty,
        (),
        DeploymentRefusal.AsksUnanswered(unanswered)
      )
      _ <- Either.cond(sweep >= 1.second, (), DeploymentRefusal.SweepTooOften(sweep))
      // Earning reads durable by name: a live set without it would earn every period a closing.
      _ <- earning(live)
      _ <- (speaking, placer) match {
        // The judge is the placer's classifier: with none, no draft could ever post.
        case (Speaking.Shadow(_) | Speaking.Within(_), Placer.Off(reason)) =>
          Left(DeploymentRefusal.SpeaksUnjudged(reason))
        case _ => Right(())
      }
      _ <- speaking match {
        // Live triage's answers hold only what it asks: a gate reading more holds everything.
        case Speaking.Shadow(limits) =>
          unread(live, limits.drafts).flatMap(_ => placementRead(live, limits))
        case Speaking.Within(limits) =>
          unread(live, limits.drafts).flatMap(_ => placementRead(live, limits))
        case Speaking.Off => Right(())
      }
      shadowNames = shadows.map(_.name)
      _ <- firstRepeat(shadowNames)
        .map(DeploymentRefusal.ShadowRepeated(_))
        .toLeft(())
      _ <- placer match {
        // A shadow asks the placer's classifier: with none, it could never be asked.
        case Placer.Off(reason) if shadows.nonEmpty =>
          Left(DeploymentRefusal.ShadowsUnasked(reason))
        case _ => Right(())
      }
      reviewed <- review match {
        case None => Right(None)
        // Live's gate is never reached with speaking off: every decision is Silence.Off.
        case Some(_) if speaking == Speaking.Off => Left(DeploymentRefusal.ReviewUnspoken)
        case Some(r) =>
          for {
            v <- shadows.find(_.name == r.shadow).toRight(DeploymentRefusal.ReviewUngated(r.shadow))
            // One edge posts the prompts: none would leave every pick unposted, two post each twice.
            at <- edges.flatMap(e => e.reviewsAt.map((e.name, _))) match {
              case Vector((_, place)) => Right(place)
              case several => Left(DeploymentRefusal.ReviewUnposted(several.map(_._1)))
            }
          } yield Some(ShadowReview(r, v.questions.speak, at))
      }
      bySource = Vector(recipe.heard.focused, recipe.heard.open, recipe.addressed)
        .exists(_.offering != Offering.All)
      _ <- (bySource, placer) match {
        // Live triage and a mention's weighing ask the placer's classifier: with none, no answer.
        case (true, Placer.Off(reason)) => Left(DeploymentRefusal.RecipeUnweighed(reason))
        case _ => Right(())
      }
      _ <- Either.cond(
        !bySource || knowledge.supplied.nonEmpty,
        (),
        DeploymentRefusal.RecipeUnsourced
      )
      _ <- read(recipe, knowledge, live)
      _ <- linked(knowledge, worksIn, reaches)
      assembled = window(assembly)
      _ <- recipe.widens(assembled).map(DeploymentRefusal.Widens(_, assembled)).toLeft(())
      machines <- Machines
        .of(machine, holding, runs)
        .left
        .map(DeploymentRefusal.MachinesMisdeclared(_))
      _ <- edges
        .flatMap(e =>
          e.machines.toVector
            .sortBy(MachineName.value)
            .filterNot(machines.all.contains)
            .map(DeploymentRefusal.MachineUndeclared(e.name, _))
        )
        .headOption
        .toLeft(())
      hosted <- hosting(edges, subagents, repositories, machines)
    } yield Deployment(
      edges,
      worksIn,
      plugins,
      policy,
      offer,
      assembly,
      placer,
      lifecycle,
      budget,
      effort,
      speaking,
      sweep,
      persona,
      reaches,
      shadows,
      knowledge,
      reviewed,
      recipe,
      jobs,
      schedules,
      visibility,
      identities,
      version,
      all,
      files,
      formats,
      subagents,
      repositories,
      hosted,
      machines
    )
  }

  /** A repository a coding subagent works in, its clone on the machine `on`, and the allowlist
    * its tools run under: served by that machine's process alone, the token its runs push with,
    * when they do, read from that process's environment file.
    */
  final case class Hosted private[deployment] (
      cloned: RepositoryClone,
      allowlist: Allowlist,
      on: MachineName
  ) extends caps.Pure

  /** The name of the edge the kit serves `repository` through. */
  def edgeOf(repository: Repository): EdgeName = EdgeName(s"repository:${repository.name}")

  /** What `repositories` hosts for `subagents`' coding types, by repository name, each on the
    * machine `machines` gives its place; refused when an
    * edge takes a hosted edge's name, a repository is declared twice, a coding type's has no clone,
    * a machine is declared to hold a repository it has no clone of, two types at one differ in
    * allowlist, a hosted repository's compile is not on its allowlist or is on it as an outside
    * command, or its shutdown is not a rule
    * its allowlist clears, or a repository's set-up is not a rule the allowlist hosting it clears
    * (a repository no coding type works in has none).
    */
  private def hosting(
      edges: Vector[ServedEdge],
      subagents: Subagents,
      repositories: Vector[RepositoryClone],
      machines: Machines
  ): Either[DeploymentRefusal, Vector[Hosted]] = {
    val coding = subagents.byType.toVector
      .sortBy((t, _) => AgentType.value(t))
      .collect { case (t, s) =>
        s.tools match {
          case Subagent.Tools.Coding(_, repository, allowlist) => Some((t, repository, allowlist))
          case Subagent.Tools.Services(_) => None
        }
      }
      .flatten
    for {
      _ <- edges
        .find(e => EdgeName.value(e.name).startsWith("repository:"))
        .map(e => DeploymentRefusal.EdgeReserved(e.name))
        .toLeft(())
      _ <- firstRepeat(repositories.map(_.repository))
        .map(DeploymentRefusal.RepositoryRepeated(_))
        .toLeft(())
      _ <- coding
        .collectFirst {
          case (t, r, _) if !repositories.exists(_.repository == r) =>
            DeploymentRefusal.CloneUndeclared(t, r)
        }
        .toLeft(())
      _ <- machines.holding.toVector
        .sortBy((r, _) => r.name)
        .collectFirst {
          case (r, m) if !repositories.exists(_.repository == r) =>
            DeploymentRefusal.HoldingUncloned(r, m)
        }
        .toLeft(())
      byRepository = coding.groupBy(_._2)
      _ <- byRepository.toVector
        .sortBy((r, _) => r.name)
        .collectFirst {
          case (r, at) if at.map(_._3).distinct.size > 1 =>
            DeploymentRefusal.AllowlistsDiffer(r, at.map(_._1))
        }
        .toLeft(())
      hosted = repositories
        .sortBy(_.repository.name)
        .flatMap(c =>
          byRepository
            .get(c.repository)
            .flatMap(_.headOption)
            .map(h => Hosted(c, h._3, machines.of(c.repository.place)))
        )
      _ <- hosted
        .flatMap(h =>
          h.cloned.compile
            .filterNot(h.allowlist.permits)
            .map(DeploymentRefusal.CompileUnlisted(h.cloned.repository, _))
        )
        .headOption
        .toLeft(())
      _ <- hosted
        .flatMap(h =>
          h.cloned.compile
            .filterNot(h.allowlist.believed(_).dominates(Integrity.Member))
            .map(DeploymentRefusal.CompileOutside(h.cloned.repository, _))
        )
        .headOption
        .toLeft(())
      _ <- hosted
        .flatMap(h =>
          h.cloned.shutdown
            .map(_.command)
            .filterNot(clears(h, _))
            .map(DeploymentRefusal.ShutdownUncleared(h.cloned.repository, _))
        )
        .headOption
        .toLeft(())
      _ <- repositories
        .sortBy(_.repository.name)
        .flatMap(c =>
          c.setUp.map(_.command).flatMap { s =>
            hosted.find(_.cloned.repository == c.repository) match {
              case None => Some(DeploymentRefusal.SetUpUnhosted(c.repository, s))
              case Some(h) if !clears(h, s) =>
                Some(DeploymentRefusal.SetUpUncleared(c.repository, s))
              case Some(_) => None
            }
          }
        )
        .headOption
        .toLeft(())
    } yield hosted
  }

  /** Whether a rule of the allowlist `hosted` runs under clears `command`. */
  private def clears(hosted: Hosted, command: Argv): Boolean =
    hosted.allowlist.cleared.exists(_.permits(command))

  /** Every schedule declared, each with its declarer: each of `plugins`', then `own`. */
  private def declared(
      plugins: Vector[Plugin],
      own: Vector[Declared[?]]
  ): Vector[(Declarer, Declared[?])] =
    plugins.flatMap(p => p.schedules.map(Declarer.Plugin(p.name) -> _)) ++
      own.map(Declarer.Deployment -> _)

  /** [[DeploymentRefusal.CompartmentUndeclared]] for the first compartment one of `plugins` or
    * `edges` names, or one of `cleared`'s clearances holds, that `visibility` does not declare.
    */
  private def undeclared(
      visibility: Visibility,
      plugins: Vector[Plugin],
      edges: Vector[ServedEdge],
      cleared: Vector[(ScheduleId, Label)]
  ): Option[DeploymentRefusal] = {
    val declared = visibility.compartments
    val named =
      plugins.flatMap(p => p.compartments.map((Requirer.ByPlugin(p.name), _))) ++
        edges.flatMap(e => e.compartments.map((Requirer.ByEdge(e.name), _)))
    named
      .collectFirst {
        case (by, c) if !declared.declared.contains(c) =>
          DeploymentRefusal.CompartmentUndeclared(by, c)
      }
      .orElse(
        cleared
          .flatMap((id, label) =>
            declared
              .undeclared(label)
              .map(DeploymentRefusal.CompartmentUndeclared(Requirer.BySchedule(id), _))
          )
          .headOption
      )
  }

  /** Whether `live`, the set live triage asks, asks every reading `recipe`'s gates read with
    * `knowledge`'s sources; [[DeploymentRefusal.RecipeUnread]] naming the first it does not.
    */
  private[deployment] def read(
      recipe: TurnRecipe,
      knowledge: Corpora,
      live: TriageQuestions
  ): Either[DeploymentRefusal, Unit] =
    live
      .unread(Gate.all(recipe.gates(knowledge)*), knowledge)
      .map(DeploymentRefusal.RecipeUnread(_))
      .toLeft(())

  /** No document: what binding a plugin's tools reads, when only their needs are checked. */
  private val Unread: PluginReads = PluginReads(
    new PluginDocs {
      def get(key: String)(using Tx^): Either[StoreError, Option[ujson.Value]] = Right(None)
      def newest(prefix: String, n: Int)(using
          Tx^
      ): Either[StoreError, Vector[(String, ujson.Value)]] = Right(Vector.empty)
    },
    new DocumentShelf {
      def current(key: DocKey, label: Label)(using Tx^): Either[StoreError, Option[Document]] =
        Right(None)
      def asOf(key: DocKey, label: Label, at: Instant)(using
          Tx^
      ): Either[StoreError, Option[Document]] = Right(None)
      def versions(key: DocKey, label: Label, n: Int)(using
          Tx^
      ): Either[StoreError, Vector[DocumentVersion]] = Right(Vector.empty)
      def labels(key: DocKey)(using Tx^): Either[StoreError, Vector[Label]] = Right(Vector.empty)
      def newest(n: Int)(using Tx^): Either[StoreError, Vector[Document]] = Right(Vector.empty)
      def referring(ref: DocRef, n: Int)(using Tx^): Either[StoreError, Vector[Document]] =
        Right(Vector.empty)
      def search(query: String, limit: Int, at: Instant)(using
          Tx^
      ): Either[StoreError, Vector[DocumentSearch.Hit]] =
        Right(Vector.empty)
    }
  )

  /** [[DeploymentRefusal.OffersUnlinked]] for the first source of `knowledge` supplying a
    * service none of `worksIn` or `reaches` names.
    */
  private def linked(
      knowledge: Corpora,
      worksIn: Vector[WorksIn],
      reaches: Vector[Reaches]
  ): Either[DeploymentRefusal, Unit] = {
    val offered = worksIn.map(_.service).toSet ++ reaches.map(_.service)
    knowledge.all
      .flatMap(source =>
        source.supplies.filterNot(offered).map(DeploymentRefusal.OffersUnlinked(source.name, _))
      )
      .headOption
      .toLeft(())
  }

  /** The most estimated tokens `assembly` draws a window within. */
  private def window(assembly: Assembly): Tokens = assembly match {
    case Assembly.Retrieval(window, _) => window
    case Assembly.Linear(window) => window
  }

  /** Whether `live`, the set live triage asks, asks [[Earning.Durable]] as a yes/no;
    * [[DeploymentRefusal.DurableUnasked]] when it does not.
    */
  private[deployment] def earning(live: TriageQuestions): Either[DeploymentRefusal, Unit] =
    live
      .unread(
        Gate.bounds(Bound.AtLeast(Reading.Yes(Earning.Durable), Earning.DurableAt)),
        Corpora.Empty
      )
      .map(_ => DeploymentRefusal.DurableUnasked)
      .toLeft(())

  private def unread(live: TriageQuestions, gate: Gate): Either[DeploymentRefusal, Unit] =
    live
      .unread(gate, Corpora.Empty)
      .map(DeploymentRefusal.SpeechUnread(_))
      .toLeft(())

  /** Whether `live` asks every reading of `limits`' placement gate, when it has one. */
  private def placementRead(
      live: TriageQuestions,
      limits: Limits
  ): Either[DeploymentRefusal, Unit] =
    limits.toRoom
      .flatMap(r => live.unread(r.gate, Corpora.Empty))
      .map(DeploymentRefusal.PlacementUnread(_))
      .toLeft(())
}
