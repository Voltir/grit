package grit.dbos.sql

import java.nio.file.Paths

import scala.util.Using
import scala.util.control.NonFatal

import grit.dbos.internal.Scratch

import org.testcontainers.images.builder.ImageFromDockerfile
import org.testcontainers.postgresql.PostgreSQLContainer
import org.testcontainers.utility.DockerImageName

/** One throwaway Postgres per test run, with a fresh database per call so suites never see
  * each other's rows. The server is the one `GRIT_TEST_POSTGRES` names (`host:port`, user and
  * password `test`) when it is set -- `scripts/it` starts one for every integration JVM --
  * and otherwise one Testcontainers container per JVM, started by the first suite that asks
  * and removed by Testcontainers' Ryuk container when the JVM exits.
  *
  * Needs Docker. Without it the first call fails and says so; there is no skip.
  */
object TestPostgres {

  /** Where to reach the server: host, port, user, password. */
  private final case class Server(host: String, port: Int, user: String, password: String) {
    def url(database: String): String = s"jdbc:postgresql://$host:$port/$database"
  }

  private lazy val server: Server =
    sys.env.get("GRIT_TEST_POSTGRES").filter(_.nonEmpty) match {
      case Some(address) =>
        address.split(':') match {
          case Array(host, port) if port.toIntOption.isDefined =>
            // scripts/it starts the container with these credentials.
            Server(host, port.toInt, "test", "test")
          case _ => sys.error(s"GRIT_TEST_POSTGRES is not host:port: $address")
        }
      case None =>
        val c = container
        Server(c.getHost, c.getMappedPort(5432), c.getUsername, c.getPassword)
    }

  private def container: PostgreSQLContainer = {
    // Set by build.mill's LivePostgres: compose's tag, and the Dockerfile compose builds it
    // from, so both run one image.
    def env(name: String): String =
      sys.env.getOrElse(name, sys.error(s"$name is unset: run tests through ./mill"))
    val image = env("GRIT_POSTGRES_IMAGE")
    // Built by every JVM that starts its own container, under compose's tag and kept
    // afterwards. Docker's layer cache makes a rebuild a no-op until the Dockerfile changes,
    // and building (rather than using the tag if present) means a stale local tag can never
    // stand in for the file. scripts/it builds it the same way.
    val built =
      try {
        new ImageFromDockerfile(image, false)
          .withDockerfile(Paths.get(env("GRIT_POSTGRES_DOCKERFILE")))
          .get()
      } catch {
        case NonFatal(e) =>
          throw new IllegalStateException(
            s"Could not build $image in Docker. Live tests need a running Docker daemon.",
            e
          )
      }
    val container =
      new PostgreSQLContainer(DockerImageName.parse(built).asCompatibleSubstituteFor("postgres"))
    // Test data is thrown away, so durability only slows the start and every write.
    container.withTmpFs(java.util.Map.of("/var/lib/postgresql", "rw"))
    // The one-String overload: the varargs one crashes Scala 3.9's capture checker
    // (docs/capture-checking.md).
    container.withCommand("postgres -c fsync=off -c synchronous_commit=off -c full_page_writes=off")
    try container.start()
    catch {
      case NonFatal(e) =>
        throw new IllegalStateException(
          s"Could not start $image in Docker. Live tests need a running Docker daemon.",
          e
        )
    }
    container
  }

  // A count only this object's own calls read, on the one thread that starts containers.
  @caps.unsafe.untrackedCaptures
  private var created = 0

  /** A new database on the run's server holding grit's schema and DBOS's, as an engine's open
    * applies them, and nothing else: no engine has opened on it. Named after `suite`, and unique
    * among the JVMs sharing that server.
    */
  def freshDatabase(suite: String): DbConfig = synchronized {
    val (name, rankings) = template
    val config = made(suite, Some(name))
    statements(config, rankings)
    config
  }

  /** A new, empty database on the run's server, named as [[freshDatabase]] names one: for a
    * suite that applies a schema itself, such as an older one a migration starts from.
    */
  def emptyDatabase(suite: String): DbConfig = synchronized(made(suite, None))

  private def made(suite: String, from: Option[String]): DbConfig = {
    created += 1
    val pid = ProcessHandle.current().pid()
    val name = s"${suite.toLowerCase.replaceAll("[^a-z0-9]", "_")}_${pid}_$created"
    // Never dropped: the server is thrown away with the run.
    Scratch.create(admin, name, from) match {
      case Left(why) => throw new IllegalStateException(why)
      case Right(scratch) => scratch.config
    }
  }

  private def admin: DbConfig = DbConfig(server.url("postgres"), server.user, server.password)

  /** This JVM's template, and the definitions of the BM25 indexes it lacks: a database migrated
    * once, copied by every [[freshDatabase]] (Postgres copies its files, a fraction of what
    * applying both schemas costs). One per JVM, so no two JVMs sharing the server contend over
    * it; nothing connects to it after.
    *
    * Its BM25 indexes are dropped and each copy builds its own from their definitions:
    * pg_textsearch keeps an index's state by the index's OID, which a copy shares with its
    * template and every other copy, so copied indexes read each other's (measured: "fragment
    * head page 1 has n_records=5 (must be 1)").
    */
  private lazy val template: (String, Vector[String]) = {
    val name = s"template_${ProcessHandle.current().pid()}"
    Scratch.create(admin, name) match {
      case Left(why) => throw new IllegalStateException(why)
      case Right(scratch) =>
        grit.dbos.engine.Engine.migrate(scratch.config)
        val indexes = rows(
          scratch.config,
          """SELECT c.oid::regclass::text, pg_get_indexdef(c.oid)
            |FROM pg_class c JOIN pg_am a ON a.oid = c.relam
            |WHERE c.relkind = 'i' AND a.amname = 'bm25'""".stripMargin
        )
        statements(scratch.config, indexes.map((index, _) => s"DROP INDEX $index"))
        (name, indexes.map(_._2))
    }
  }

  /** The first two columns of `sql`'s rows on `config`'s database. */
  private def rows(config: DbConfig, sql: String): Vector[(String, String)] =
    Using.resource(config.connect("test-template")) { c =>
      Using.resource(c.createStatement()) { st =>
        Using.resource(st.executeQuery(sql)) { rs =>
          val out = Vector.newBuilder[(String, String)]
          while (rs.next()) out += ((rs.getString(1), rs.getString(2)))
          out.result()
        }
      }
    }

  /** Runs `sql`, each in turn, on `config`'s database. */
  private def statements(config: DbConfig, sql: Vector[String]): Unit =
    Using.resource(config.connect("test-template")) { c =>
      Using.resource(c.createStatement())(st => sql.foreach(st.execute))
    }
}
