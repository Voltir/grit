package grit.core.host

import utest.*

/** [[ShellReads.writing]]: which reads would write a file. */
object ShellReadsTests extends TestSuite {

  private def argv(words: String*): Argv =
    Argv.of(words.head, words.tail*).fold(e => throw new java.lang.AssertionError(e), identity)

  val tests = Tests {
    test("git's log, show and diff with `--output`, glued or as the next word, are writing") {
      val output =
        "runs `git log`, `git show` and `git diff` only to print what they show: with no " +
          "`--output`. Change files with `edit` and `write`."
      Vector("log", "show", "diff")
        .flatMap { c =>
          Vector(argv("git", c, "--output=x"), argv("git", c, "--output", "x"))
        }
        .map(ShellReads.writing) ==> Vector.fill(6)(Some(output))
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
