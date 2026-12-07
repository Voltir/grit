package grit.core.host

import utest.*

/** [[ShellReads.writing]]: which reads would write a file. */
object ShellReadsTests extends TestSuite {

  private def argv(words: String*): Argv =
    Argv.of(words.head, words.tail*).fold(e => throw new java.lang.AssertionError(e), identity)

  val tests = Tests {
    test("any git command with `--output`, glued or as the next word, is writing") {
      val output =
        "runs `git` with no `--output`: what git prints is shown here, never written to a " +
          "file. Change files with `edit` and `write`."
      (Vector("log", "show", "diff")
        .flatMap { c =>
          Vector(argv("git", c, "--output=x"), argv("git", c, "--output", "x"))
        } ++ Vector(
        argv("git", "stash", "show", "--output=x"),
        argv("git", "stash", "show", "--output", "x"),
        argv("git", "stash", "list", "--output=x")
      )).map(ShellReads.writing) ==> Vector.fill(9)(Some(output))
    }

    test(
      "git's reads without `--output` itself, `--output-indicator-new` among them, are not writing"
    ) {
      Vector(
        argv("git", "log", "--output-indicator-new=+"),
        argv("git", "diff", "--no-index", "a", "b"),
        argv("git", "show", "HEAD")
      ).map(ShellReads.writing) ==> Vector.fill(3)(None)
    }
  }
}
