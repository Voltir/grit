package grit.host.git

import java.nio.file.Path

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
