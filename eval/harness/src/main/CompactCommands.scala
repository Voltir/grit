package grit.eval.harness.main

import java.nio.file.Path
import java.time.Duration

import grit.assembly.estimate.CharEstimate
import grit.core.id.WorkflowId
import grit.core.message.Tokens
import grit.core.secret.Secret
import grit.dbos.sql.DbConfig
import grit.eval.harness.sent.{Compaction, TurnSent}
import grit.kit.environment.DotEnv
import grit.models.{JevClassifier, JevConfig, OpenRouterConfig, OpenRouterProvider}

import Cli.*

/** Spike (result compaction, not for main): `compact`, one recorded turn's tool results
  * dumped to `--out` as JSON for an offline replay; with `--jev true`, each result's chunks
  * judged by Jev (one request a result); with `--flash <n>`, `n` results spread over the turn
  * extracted by `--flash-model` through OpenRouter. Keys from the environment over
  * GRIT_ENV_FILE. Spends nothing without those flags.
  */
private[main] object CompactCommands {

  private[main] def compact(f: Map[String, String]): Either[String, Unit] =
    for {
      url <- need(f, "url")
      workflow <- need(f, "workflow").map(WorkflowId(_))
      out <- need(f, "out").map(Path.of(_))
      config <- DbConfig.fromEnv(sys.env.updated(DbConfig.UrlVar, url)).left.map(_.message)
      sent <- opened(config)(TurnSent.read(_, workflow))
      floor = f.get("floor").flatMap(_.toLongOption).fold(Compaction.Floor)(Tokens(_))
      dumped = Compaction.dump(sent, CharEstimate, floor)
      results = dumped("results").arr.toVector
      env <- DotEnv.loadDefault(sys.env)
      _ <-
        if (!f.get("jev").contains("true")) Right(())
        else
          JevConfig.fromEnv(env).left.map(_.toString).map { c =>
            val jev = new JevClassifier(c)
            // Read-only results only: `run` answers are capped since grit/897 D-B.
            val own = dumped("own").num
            val pool = results.filter(r =>
              !r("error").bool && r("readOnly").bool && r("msg").num >= own &&
                r("estimate").num >= Tokens.value(Compaction.Floor).toDouble
            )
            val cap = f.get("jev-max-tokens").flatMap(_.toLongOption).getOrElse(400000L)
            var spent = 0L
            val sizes = f
              .get("jev-sizes")
              .fold(Compaction.Sizes)(_.split(',').toVector.flatMap(_.toIntOption))
            sizes.foreach { size =>
              pool.foreach { r =>
                if (spent < cap)
                  Compaction.judged(jev, r, size) match {
                    case Right(j) =>
                      spent += j("input").num.toLong
                      r(s"jev$size") = j
                    case Left(e) => r(s"jevError$size") = e.toString
                  }
              }
            }
            println(s"jev: $spent input tokens")
          }
      _ <- f.get("flash").fold[Either[String, Unit]](Right(())) { raw =>
        for {
          n <- raw.toIntOption.toRight(s"--flash is not a whole number: $raw")
          key <- Secret.read(env, OpenRouterConfig.KeyVar).left.map(_.toString)
        } yield {
          val provider = new OpenRouterProvider(
            key,
            OpenRouterConfig(
              f.getOrElse("flash-model", "deepseek/deepseek-v4.1-flash-20260910"),
              1024,
              OpenRouterConfig.Endpoint,
              Duration.ofSeconds(120)
            )
          )
          val pool = results.filterNot(_("error").bool)
          val step = math.max(1, pool.size / math.max(1, n))
          pool.indices.filter(_ % step == 0).take(n).foreach { k =>
            pool.lift(k).foreach { r =>
              Compaction.extracted(provider, r) match {
                case Right(x) => r("flash") = x
                case Left(e) => r("flashError") = e
              }
            }
          }
        }
      }
      _ <- mkdirs(out.getParent)
      _ <- write(out, ujson.write(dumped))
    } yield println(s"written: $out (${results.size} results)")
}
