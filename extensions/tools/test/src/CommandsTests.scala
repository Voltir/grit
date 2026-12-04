package grit.tools

import grit.core.host.Argv

import utest.*

/** [[Commands.of]]: the commands one `run` call starts, in order, and what it refuses. */
object CommandsTests extends TestSuite {

  private def argv(words: String*): Argv =
    Argv.of(words.head, words.tail*).fold(e => throw new java.lang.AssertionError(e), identity)

  private val status = argv("git", "status")
  private val commit = argv("git", "commit", "-m", "x")

  val tests = Tests {
    test("a first command and up to 4 after it, in order, the last of them the last") {
      val after = Vector(argv("./mill", "compile"), status, argv("git", "add", "-A"))
      (
        Commands.of(status, after).map(c => (c.all, c.last)),
        Commands.of(status, Vector.fill(4)(status)).isRight
      ) ==> (
        Right((Vector(status) ++ after, argv("git", "add", "-A"))),
        true
      )
    }

    test("more than 4 after the first is refused") {
      Commands.of(status, Vector.fill(5)(status)) ==> Left(
        "`then` lists at most 4 commands after this one, not 5."
      )
    }

    test("a git commit may only be the last: one with a command after it is refused") {
      val refused =
        "`git commit` may only be the last command, and `git commit -m x` comes before " +
          "`git status`."
      (
        Commands.of(commit, Vector(status)),
        Commands.of(status, Vector(commit, status))
      ) ==> (Left(refused), Left(refused))
    }

    test("a commit alone, or as the last of several, is a call's commands") {
      (
        Commands.of(commit, Vector.empty).map(_.last),
        Commands.of(status, Vector(commit)).map(_.last),
        Commands.of(argv("git", "-C", "sub", "commit", "-m", "x"), Vector.empty).isRight,
        Commands.of(status, Vector(argv("git", "log", "--commit"), status)).isRight,
        Commands.of(argv("git", "-C", "sub", "commit", "-m", "x"), Vector(status))
      ) ==> (
        Right(commit),
        Right(commit),
        true,
        true,
        Left(
          "`git commit` may only be the last command, and `git -C sub commit -m x` comes " +
            "before `git status`."
        )
      )
    }
  }
}
