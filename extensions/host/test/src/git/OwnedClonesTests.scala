package grit.host.git

import java.nio.file.{Files, Path}

import scala.compiletime.testing.typeCheckErrors
import scala.jdk.CollectionConverters.*

import grit.core.host.HostError
import grit.host.checkout.Redaction
import grit.host.git.GitFixture.*

import utest.*

/** [[OwnedClones]], [[OriginUrl]] and [[SshKey]]: what an owned clone is declared with. */
object OwnedClonesTests extends TestSuite {

  val tests = Tests {

    test("scp-like ssh and https are origins; https with a password is not") {
      Vector(
        "git@github.com:acme/app.git",
        "ssh://git@github.com/acme/app.git",
        "ssh://fake/x",
        "https://github.com/acme/app.git",
        "/srv/app.git",
        "https://x:ghs_t@github.com/acme/app.git",
        "https://ghs_t@github.com/acme/app.git",
        "ssh://-oProxyCommand=evil/x",
        "git@-oProxyCommand=evil:x",
        "http://github.com/acme/app.git",
        "relative/app.git",
        "git@github.com:acme/app.git\n"
      ).map(OriginUrl.of(_).isRight) ==>
        Vector(true, true, true, true, true, false, false, false, false, false, false, false)
    }

    test(
      "an absent owned clone is cloned from a bare origin on disk; ready again leaves it; one " +
        "with another origin is Failed, naming both"
    ) {
      inRepository { repo =>
        val under = repo.source.resolveSibling("owned")
        val origin = OriginUrl
          .of(repo.origin.toString)
          .getOrElse(throw new IllegalArgumentException(repo.origin.toString))
        val processes =
          OwnedClones.processes(under, repo.environment, Redaction.of(Map.empty), None)
        val first = OwnedClones.ready(processes, repository, origin, under)
        val clone = under.resolve(repository.name)
        val cloned = Files.isDirectory(clone.resolve(".git"))
        val marker = clone.resolve("marker")
        if (cloned) { val _ = Files.writeString(marker, "kept") }
        val again = OwnedClones.ready(processes, repository, origin, under)

        val elsewhere = repo.source.resolveSibling("elsewhere")
        val _ = Files.createDirectories(elsewhere)
        val _ = git(repo, elsewhere, "clone", "--quiet", repo.source.toString, "grit")
        val other = OwnedClones.ready(
          OwnedClones.processes(elsewhere, repo.environment, Redaction.of(Map.empty), None),
          repository,
          origin,
          elsewhere
        )
        (
          first,
          cloned,
          again,
          Files.exists(marker),
          other.left.map {
            case HostError.Failed(why) =>
              why.contains(repo.source.toString) && why.contains(repo.origin.toString)
            case _ => false
          }
        ) ==> (Right(clone), true, Right(clone), true, Left(true))
      }
    }

    test("an owned clone's fetch runs ssh with the key, IdentityAgent=none and no SSH_AUTH_SOCK") {
      inRepository { repo =>
        val dir = repo.source.getParent
        val bin = Files.createDirectories(dir.resolve("bin"))
        val record = dir.resolve("ssh-record")
        val ssh = bin.resolve("ssh")
        val _ = Files.writeString(
          ssh,
          s"#!/bin/sh\n{ printf 'arg %s\\n' \"$$@\"; env; } > $record\nexit 255\n"
        )
        val _ = ssh.toFile.setExecutable(true)
        val key = dir.resolve("deploy-key")
        val environment = repo.environment ++ Map(
          "PATH" -> s"$bin:${repo.environment.getOrElse("PATH", "")}",
          "SSH_AUTH_SOCK" -> dir.resolve("agent.sock").toString
        )
        val under = dir.resolve("owned")
        val ready = OwnedClones.ready(
          OwnedClones.processes(
            under,
            environment,
            Redaction.of(Map.empty),
            SshKey.of(key).toOption
          ),
          repository,
          OriginUrl.of("ssh://fake/x").getOrElse(throw new IllegalArgumentException("origin")),
          under
        )
        val seen = Files.readAllLines(record).asScala.toVector
        val args = seen.collect { case s"arg $a" => a }
        (
          args.containsSlice(
            Vector(
              "-i",
              key.toString,
              "-o",
              "IdentitiesOnly=yes",
              "-o",
              "IdentityAgent=none",
              "-o",
              "BatchMode=yes"
            )
          ),
          seen.exists(_.startsWith("SSH_AUTH_SOCK=")),
          ready.left.map(
            _.message.endsWith("The origin must fetch with the key named, or with none.")
          )
        ) ==> (true, false, Left(true))
      }
    }

    test(
      "an owned clone fetching from the declared repository at another of its addresses, by " +
        "https or ssh, is ready as it is"
    ) {
      inRepository { repo =>
        Vector(
          "https://github.com/acme/grit.git" -> "https://github.com/acme/grit",
          "https://github.com/acme/grit" -> "git@github.com:acme/grit.git",
          "git@github.com:acme/grit.git" -> "https://github.com/acme/grit.git"
        ).zipWithIndex.map { case ((theirs, declared), i) =>
          val under = repo.source.resolveSibling(s"owned-$i")
          val clone = under.resolve(repository.name)
          val _ = Files.createDirectories(under)
          val _ = git(repo, under, "init", "--quiet", repository.name)
          val _ = git(repo, clone, "remote", "add", "origin", theirs)
          OwnedClones
            .ready(
              OwnedClones.processes(under, repo.environment, Redaction.of(Map.empty), None),
              repository,
              OriginUrl.of(declared).fold(sys.error, identity),
              under
            )
            .map(_ == clone)
        } ==> Vector.fill(3)(Right(true))
      }
    }

    test("a remote is an origin, but an origin is a remote only as Remote.of makes it") {
      (
        typeCheckErrors(
          "def f(r: grit.host.git.Remote): grit.host.git.OriginUrl = r"
        ).map(_.message),
        typeCheckErrors(
          "def f(o: grit.host.git.OriginUrl): grit.host.git.Remote = o"
        ).map(_.message.split("\\s+").mkString(" "))
      ) ==> (Nil, List("Found: (o : grit.host.git.OriginUrl) Required: grit.host.git.Remote"))
    }

    test("a key path with a space or $ is refused") {
      Vector(
        "/home/me/.ssh/grit-deploy",
        "/home/me/.ssh/grit deploy",
        "/home/me/.ssh/$HOME",
        "/home/me/.ssh/a;rm",
        "relative/key"
      ).map(p => SshKey.of(Path.of(p)).isRight) ==> Vector(true, false, false, false, false)
    }
  }
}
