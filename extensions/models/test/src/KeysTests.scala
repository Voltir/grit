package grit.models

import grit.core.secret.{Named, Secret, Variable}

import utest.*

/** [[Keys.of]]: the gateways' keys, read from the environment as secrets. */
object KeysTests extends TestSuite {

  val tests = Tests {
    test(
      "every gateway's key variable is named like a secret, so reading one is never refused for its name"
    ) {
      (Vector(OpenRouterConfig.KeyVar, JevConfig.KeyVar) ++ MessagesApi.values.map(_.keyVar))
        .map(v => Variable.value(v) -> Named.variable(Variable.value(v))) ==> Vector(
        "OPENROUTER_API_KEY" -> true,
        "JEV_API_KEY" -> true,
        "ANTHROPIC_API_KEY" -> true,
        "DEEPSEEK_API_KEY" -> true
      )
    }

    test(
      "an unset key is no key and a blank one is refused naming its variable; DeepSeek's alone is keys; none set is the stub"
    ) {
      (
        Keys.of(Map.empty),
        Keys.of(Map("OPENROUTER_API_KEY" -> " \n")),
        Keys.of(Map("ANTHROPIC_API_KEY" -> " sk-ant-1 ")).map(_.map(_.toString)),
        Keys.of(Map("DEEPSEEK_API_KEY" -> "sk-1")).map(_.map(_.toString))
      ) ==> (
        Right(None),
        Left(Secret.Refusal.Blank(OpenRouterConfig.KeyVar)),
        Right(Some("Keys(openRouter: unset, anthropic: set, deepseek: unset)")),
        Right(Some("Keys(openRouter: unset, anthropic: unset, deepseek: set)"))
      )
    }
  }
}
