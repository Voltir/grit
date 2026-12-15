package grit.kit.environment

import grit.core.host.MachineName
import grit.core.model.{Assignment, ModelId, ModelRef, Policy, Upstream}
import grit.core.secret.Secret
import grit.kit.deployment.{Deployments, Placer}
import grit.models.{JevConfig, MessagesApi, OpenRouterConfig}

import utest.*

/** What [[Secrets.of]] reads from the environment, and refuses. */
object SecretsTests extends TestSuite {

  private val db = Map("GRIT_DATABASE_URL" -> "jdbc:postgresql://localhost:5432/grit_test")

  val tests = Tests {
    test("Jev's settings are read only for Jev as placer, and a blank key is refused, naming it") {
      val jev = Deployments.accepted(placer = Placer.Jev)
      val stub = Deployments.accepted(placer = Placer.Stub)
      (
        Secrets
          .of(db + ("JEV_API_KEY" -> "sk-jev-1"), jev, Right("test-machine"))
          .map(_.jev.map(_.apiKey.variable)),
        Secrets
          .of(db + ("JEV_API_KEY" -> "sk-jev-1"), stub, Right("test-machine"))
          .map(_.jev.map(_.apiKey.variable)),
        Secrets.of(db + ("JEV_API_KEY" -> " "), jev, Right("test-machine")).map(_ => ())
      ) ==> (
        Right(Some(JevConfig.KeyVar)),
        Right(None),
        Left(SecretsRefusal.Key(Secret.Refusal.Blank(JevConfig.KeyVar)))
      )
    }

    test("a key refused is said in one line naming its variable, never its value") {
      val d = Deployments.accepted()
      val jev = Deployments.accepted(placer = Placer.Jev)
      Vector(
        Secrets.of(db + ("OPENROUTER_API_KEY" -> " "), d, Right("test-machine")),
        Secrets.of(db + ("ANTHROPIC_API_KEY" -> ""), d, Right("test-machine")),
        Secrets.of(db + ("JEV_API_KEY" -> " \t"), jev, Right("test-machine")),
        Secrets.of(db, jev, Right("test-machine"))
      ).map(_.left.map(_.message).map(_ => ())) ==> Vector(
        Left("OPENROUTER_API_KEY is set but blank"),
        Left("ANTHROPIC_API_KEY is set but blank"),
        Left("JEV_API_KEY is set but blank"),
        Left("JEV_API_KEY is not set")
      )
    }

    test("without a model key the model is the stub; a blank key is refused, naming it") {
      val d = Deployments.accepted()
      (
        Secrets.of(db, d, Right("test-machine")).map(_.keys.map(_.toString)),
        Secrets
          .of(db + ("OPENROUTER_API_KEY" -> "sk-or-1"), d, Right("test-machine"))
          .map(_.keys.map(_.toString)),
        Secrets.of(db + ("OPENROUTER_API_KEY" -> " "), d, Right("test-machine")).map(_ => ()),
        Secrets.of(db + ("ANTHROPIC_API_KEY" -> ""), d, Right("test-machine")).map(_ => ())
      ) ==> (
        Right(None),
        Right(Some("Keys(openRouter: set, anthropic: unset, deepseek: unset)")),
        Left(SecretsRefusal.Key(Secret.Refusal.Blank(OpenRouterConfig.KeyVar))),
        Left(SecretsRefusal.Key(Secret.Refusal.Blank(MessagesApi.Anthropic.keyVar)))
      )
    }

    test(
      "either model key alone serves a policy whose every pair it reaches; a pair whose key is unset is refused, naming the variable and the pair"
    ) {
      val direct = (for {
        id <- ModelId.of("anthropic/claude-haiku-5-5")
        turn = Assignment(ModelRef(id, Some(Upstream.AnthropicApi)), 100, None)
        d <- Deployments.of(policy = Policy.one(turn, turn, turn, turn)).toOption
      } yield d).getOrElse(sys.error("the direct deployment"))
      val viaOpenRouter = Deployments.accepted()
      val anthropic = db + ("ANTHROPIC_API_KEY" -> "sk-ant-1")
      val openRouter = db + ("OPENROUTER_API_KEY" -> "sk-or-1")
      def refusal(s: Either[SecretsRefusal, Secrets]): Option[String] =
        s.left.toOption.map(_.message)
      (
        refusal(Secrets.of(anthropic, direct, Right("test-machine"))),
        refusal(Secrets.of(openRouter, viaOpenRouter, Right("test-machine"))),
        refusal(Secrets.of(openRouter, direct, Right("test-machine"))),
        refusal(Secrets.of(anthropic, viaOpenRouter, Right("test-machine")))
      ) ==> (
        None,
        None,
        Some(
          "ANTHROPIC_API_KEY is not set, but the model catalog calls anthropic/claude-haiku-5-5 @ api.anthropic.com, which needs it"
        ),
        Some(
          "OPENROUTER_API_KEY is not set, but the model catalog calls openai/gpt-oss-120b, which needs it"
        )
      )
    }

    test(
      "the machine's admissions are in GRIT_ADMISSIONS, else XDG_STATE_HOME's grit/admissions, else HOME's .local/state/grit/admissions; none named, none; a relative one refused"
    ) {
      val d = Deployments.accepted()
      (
        Secrets
          .of(
            db + ("GRIT_ADMISSIONS" -> "/run/adm") + ("HOME" -> "/home/u"),
            d,
            Right("test-machine")
          )
          .map(_.admissions),
        Secrets
          .of(db + ("XDG_STATE_HOME" -> "/state") + ("HOME" -> "/home/u"), d, Right("test-machine"))
          .map(_.admissions),
        Secrets.of(db + ("HOME" -> "/home/u"), d, Right("test-machine")).map(_.admissions),
        Secrets.of(db, d, Right("test-machine")).map(_.admissions),
        Secrets.of(db + ("XDG_STATE_HOME" -> "state"), d, Right("test-machine")).map(_ => ())
      ) ==> (
        Right(Some(java.nio.file.Path.of("/run/adm"))),
        Right(Some(java.nio.file.Path.of("/state/grit/admissions"))),
        Right(Some(java.nio.file.Path.of("/home/u/.local/state/grit/admissions"))),
        Right(None),
        Left(SecretsRefusal.AdmissionsDir("XDG_STATE_HOME must be an absolute path"))
      )
    }
    test(
      "the file area's directory is GRIT_FILES_DIR when set, an absolute path; unset, none is named"
    ) {
      val d = Deployments.accepted()
      (
        Secrets.of(db, d, Right("test-machine")).map(_.files),
        Secrets
          .of(db + ("GRIT_FILES_DIR" -> "/var/cache/grit-files"), d, Right("test-machine"))
          .map(_.files),
        Secrets.of(db + ("GRIT_FILES_DIR" -> "cache/files"), d, Right("test-machine")).map(_ => ())
      ) ==> (
        Right(None),
        Right(Some(java.nio.file.Path.of("/var/cache/grit-files"))),
        Left(SecretsRefusal.FilesDir("GRIT_FILES_DIR must be an absolute path"))
      )
    }
    test(
      "the machine is the host's name unless GRIT_MACHINE overrides it; an unusable host with no override is HostUnnamed"
    ) {
      val d = Deployments.accepted()
      val machine = (env: Map[String, String], host: Either[String, String]) =>
        Secrets.of(env, d, host).map(s => MachineName.value(s.machine))
      (
        machine(db, Right("CaveMachine.lan")),
        machine(db + ("GRIT_MACHINE" -> "desktop"), Right("CaveMachine.lan")),
        machine(db + ("GRIT_MACHINE" -> "desktop"), Right("build_box")),
        machine(db + ("GRIT_MACHINE" -> "desktop"), Left("unreadable")),
        machine(db, Right("build_box")),
        machine(db, Left("unreadable")),
        machine(db + ("GRIT_MACHINE" -> "Desktop"), Right("pop-os"))
      ) ==> (
        Right("cavemachine"),
        Right("desktop"),
        Right("desktop"),
        Right("desktop"),
        Left(
          SecretsRefusal.HostUnnamed(
            "the host build_box: a machine's name holds '_', not a lowercase letter, a digit or '-': build_box"
          )
        ),
        Left(SecretsRefusal.HostUnnamed("unreadable")),
        Left(
          SecretsRefusal.MachineMalformed(
            "a machine's name holds 'D', not a lowercase letter, a digit or '-': Desktop"
          )
        )
      )
    }

    test("the clones GRIT_REPOSITORIES declares are read unchecked; one malformed refuses") {
      val d = Deployments.accepted()
      val clones = (repositories: String) =>
        Secrets
          .of(
            db ++ Map("GRIT_REPOSITORIES" -> repositories, "GRIT_COPIES" -> "/c"),
            d,
            Right("box")
          )
          .map(_.clones.held.map(h => (h.repository.name, h.source)))
      (clones("grit=/nowhere/grit"), clones("grit")) ==> (
        Right(Vector(("grit", CloneSource.Existing(java.nio.file.Path.of("/nowhere/grit"))))),
        Left(SecretsRefusal.ClonesMalformed("GRIT_REPOSITORIES: 'grit' is not name=path"))
      )
    }
  }
}
