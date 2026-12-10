package grit.app.main

import grit.app.config.{Budgets, Claimed, LifecycleEnv, RepositoriesEnv}
import grit.assembly.linear.LinearAssembler
import grit.assembly.retrieval.RetrievalAssembler
import grit.core.edge.{ServedEdge, Variable}
import grit.core.files.{FileArea, Formats}
import grit.core.host.Argv
import grit.core.identity.{Identities, Vouching}
import grit.core.model.Policy
import grit.core.persona.Persona
import grit.core.place.{Reaches, WorksIn}
import grit.core.recipe.TurnRecipe
import grit.core.speech.Speaking
import grit.core.visibility.{Cap, Cleared, Compartments, Integrity, Party}
import grit.formats.choice.Defaults
import grit.kit.deployment.{
  Assembly,
  Deployment,
  Offer,
  Offered,
  Placer,
  PullRequests,
  RepositoryClone
}
import grit.mcp.github.GitHubRepository
import grit.models.{JevConfig, OpenRouterConfig, Seed}
import grit.slack.edge.SlackAccounts
import grit.slack.event.TeamId
import grit.tools.SourceTools

import RunChoices.*
import PluginChoices.*
import Clearances.*
import ServedEdges.*

/** The reference `Deployment`, read from the environment. */
private[main] object Deploying {

  /** The formats its files are read with, and so the kinds of Drive file knowledge cards. */
  private[main] val Formatted: Formats = Defaults.formats

  private[main] val StubPlacerVar = "GRIT_STUB_TOPICS"

  /** Jev when `JEV_API_KEY` is set (its value is [[Secrets]]'s to read); else the stub when
    * `GRIT_STUB_TOPICS` is `1`; else none, saying why.
    */
  private[main] def placer(env: Map[String, String]): Placer =
    if (env.contains(Variable.value(JevConfig.KeyVar))) Placer.Jev
    else if (env.get(StubPlacerVar).map(_.trim).contains("1")) Placer.Stub
    else Placer.Off(s"${JevConfig.KeyVar} is not set")

  /** The model policy: the seed catalog's ([[Seed]]), with the roles' variables laid over it
    * ([[OpenRouterConfig.policy]]) whichever gateway's key is set, or none: without a key the
    * stub answers, under the policy a keyed run would pin.
    */
  private[main] def policy(env: Map[String, String]): Either[String, Policy] =
    Seed.catalog.flatMap(seed => OpenRouterConfig.policy(env, seed.policy).left.map(_.message))

  /** The reference deployment as `env` declares it, serving `edges` with the tools `offered`,
    * the conversations `worksIn` links working in their services and `reaches` links reaching
    * theirs, each turn shaped by `recipe`, its days beginning in `zone`.
    * Serving any edge, it caps a day at [[Budgets.ServeDefault]] when
    * `GRIT_DAILY_USD` is. When Slack is served from the workspace `slackIn`
    * ([[SlackEdge.installedIn]]), it trusts the Slack attester for that workspace's accounts
    * ([[SlackAccounts.realm]]), and refuses unless one of `edges` is that attester; its
    * administrators are those `GRIT_ADMINS` names there ([[visibility]]). With
    * [[DriveKeyVar]] set, `service:drive` is shared ([[visibility]]), its results are believed
    * up to member, and Drive is cleared for the top label, since its files are already
    * Google's. With [[ConsoleSiteVar]] set, `service:search_console` is shared and cleared for
    * the top label as Drive is, and its rows believed at member, a row being Google's count over
    * many searches with no one author. With [[AnalyticsPropertiesVar]] set, `service:analytics`
    * is shared and cleared for the top label as Drive is, and its rows believed at member: a row
    * may carry text a site's visitor wrote (a page's path or title, a session's source), and the
    * tool writes each value as a JSON string. With [[ChatEdges.ScoutVar]] set, every conversation in a directory reaches
    * `service:scout` and its results are believed up to member, since scout reports what the
    * compiler read of that conversation's own checkout. It declares the clones `repositories`.
    * The first variable malformed, or the deployment refused, is the failure.
    */
  /** The clones `env` declares ([[RepositoriesEnv.declared]]), each a directory on this machine,
    * its working copies made where [[RepositoriesEnv.copies]] says, its commits compiled first
    * with `compile` and its sources read as `sources` names, and its runs pushed to the GitHub
    * repository [[RepositoriesEnv.remotes]] names for it, with the token
    * [[RepositoriesEnv.RemoteTokenVar]] holds; none when [[RepositoriesEnv.RepositoriesVar]] is
    * unset. Why not: as those refuse, a clone that is no directory, or a remote that is not
    * `owner/repo`.
    */
  private[main] def clones(
      env: Map[String, String],
      compile: Option[Argv],
      sources: Option[SourceTools]
  ): Either[String, Vector[RepositoryClone]] =
    RepositoriesEnv.declared(env).flatMap { declared =>
      if (declared.isEmpty) Right(Vector.empty)
      else
        for {
          named <- RepositoriesEnv.remotes(env, declared)
          copies <- RepositoriesEnv.copies(env)
          made <- declared.foldLeft[Either[String, Vector[RepositoryClone]]](Right(Vector.empty)) {
            case (kept, (repository, at)) =>
              for {
                made <- kept
                _ <- Either.cond(
                  java.nio.file.Files.isDirectory(at),
                  (),
                  s"${RepositoriesEnv.RepositoriesVar} names $at as a clone, which is no " +
                    "directory here"
                )
                pullRequests <- named.get(repository) match {
                  case None => Right(PullRequests.Off)
                  case Some(full) =>
                    GitHubRepository
                      .declared(full, grit.core.secret.Variable(RepositoriesEnv.RemoteTokenVar))
                      .map(PullRequests.FromWorkCommand(_))
                      .left
                      .map(why => s"${RepositoriesEnv.RemoteRepositoriesVar}: $why")
                }
              } yield made :+ RepositoryClone(
                repository,
                at,
                copies,
                compile,
                sources,
                None,
                pullRequests
              )
          }
        } yield made
    }

  private[main] def deployment(
      env: Map[String, String],
      offered: Offered,
      edges: Vector[ServedEdge],
      worksIn: Vector[WorksIn],
      zone: java.time.ZoneId,
      slackIn: Option[TeamId] = None,
      reaches: Vector[Reaches] = Vector.empty,
      recipe: TurnRecipe = TurnRecipe.Shipped,
      repositories: Vector[RepositoryClone] = Vector.empty
  ): Either[String, Deployment] = {
    val serving = edges.nonEmpty
    for {
      window <- tokens(env, BudgetVar, LinearAssembler.DefaultBudget)
      tail <- tokens(env, TailVar, RetrievalAssembler.DefaultTail)
      retrieving <- assemblerChoice(env)
      rounds <- toolRounds(env)
      models <- policy(env)
      effort <- effortRouting(env)
      sweep <- sweepEvery(env)
      expiry <- filesExpiry(env)
      lifecycle <- LifecycleEnv.of(env)
      spend <- Budgets.fromEnv(env, zone, if (serving) Budgets.ServeDefault else None)
      domains <- Claimed.fromEnv(env)
      trusted <- slackIn.fold[Either[String, Vector[Vouching]]](Right(Vector.empty))(team =>
        SlackAccounts
          .realm(team)
          .map(realm => Vector(Vouching(SlackAccounts.Attester, realm)))
          .left
          .map(why => s"the Slack team grit is installed in: $why")
      )
      identities <- Identities.of(trusted, domains).left.map(_.message)
      named <- admins(env)
      declared <- RepositoriesEnv.declared(env)
      capped <- caps(env, declared.map(_._1))
      drive <- DriveAt
      // Serving Drive, its place is shared, believed at member, and Drive cleared for the top.
      driving = env.contains(DriveKeyVar)
      scout <- ChatEdges.ScoutAt
      // With scout declared, every directory reaches it, its results believed at member.
      scouting = env.contains(ChatEdges.ScoutVar)
      console <- ConsoleAt
      // Serving Search Console, the same: the cap alone decides what its rows are believed at.
      consoling = env.contains(ConsoleSiteVar)
      analytics <- AnalyticsAt
      // Serving Analytics, the same: a row may carry what a visitor wrote, believed at member.
      analysing = env.contains(AnalyticsPropertiesVar)
      visible <- visibility(
        named,
        slackIn,
        cleared(models) ++
          Option.when(driving)(Cleared(Party.Service(drive), Compartments.Shipped.top)) ++
          Option.when(consoling)(Cleared(Party.Service(console), Compartments.Shipped.top)) ++
          Option.when(analysing)(Cleared(Party.Service(analytics), Compartments.Shipped.top)),
        capped ++ Option.when(driving)(Cap(drive.place, Integrity.Member)) ++
          Option.when(consoling)(Cap(console.place, Integrity.Member)) ++
          Option.when(analysing)(Cap(analytics.place, Integrity.Member)) ++
          Option.when(scouting)(Cap(scout.place, Integrity.Member)),
        Option.when(driving)(drive.place).toVector ++
          Option.when(consoling)(console.place) ++
          Option.when(analysing)(analytics.place)
      )
      plugins <- pluginChoice(env, visible, zone, Formatted)
      deployment <- Deployment
        .of(
          visibility = visible,
          edges = edges,
          worksIn = worksIn,
          reaches = reaches ++ Option.when(scouting)(ChatEdges.scoutReaches(scout)),
          plugins = plugins,
          policy = models,
          offer = Offer(offered, rounds),
          recipe = recipe,
          assembly = if (retrieving) Assembly.Retrieval(window, tail) else Assembly.Linear(window),
          placer = placer(env),
          lifecycle = lifecycle,
          budget = spend,
          effort = effort,
          // grit's own deployment never speaks where it was not addressed; a deployment that
          // does declares its limits (ADR 0022).
          speaking = Speaking.Off,
          sweep = sweep,
          // The reference deployment is grit itself, in a terminal and in Slack alike.
          persona = Persona.Grit,
          identities = identities,
          files = FileArea.Bounds.Default.copy(expiry = expiry),
          formats = Formatted,
          repositories = repositories
        )
        .left
        .map(_.message)
    } yield deployment
  }
}
