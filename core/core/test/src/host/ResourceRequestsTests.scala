package grit.core.host

import utest.*

object ResourceRequestsTests extends TestSuite {
  private def argv(program: String, args: String*): Argv =
    Argv.of(program, args*).fold(e => throw new IllegalArgumentException(e), identity)

  private def request(capacity: String, memory: String, cpu: String): ResourceRequest =
    (for {
      name <- CapacityName.of(capacity)
      amount <- Amount.of(memory, cpu)
    } yield ResourceRequest(name, amount))
      .fold(e => throw new IllegalArgumentException(e), identity)

  val tests = Tests {
    test(
      "the first line beginning a command names it: scripts/check before ./mill, none ./mill shutdown before ./mill; none begins, none; a three-word line refused naming line 2"
    ) {
      val text =
        """# grit's requests
          |
          |none ./mill shutdown
          |build 12Gi 8 scripts/check
          |build 4Gi 2 ./mill
          |""".stripMargin
      val read = ResourceRequests.read(text)
      read.map(r =>
        Vector(
          r.requestOf(argv("scripts/check", "grit.core")),
          r.requestOf(argv("./mill", "grit.core.compile")),
          r.requestOf(argv("./mill", "shutdown")),
          r.requestOf(argv("git", "status"))
        )
      ) ==> Right(
        Vector(
          Some(request("build", "12Gi", "8")),
          Some(request("build", "4Gi", "2")),
          None,
          None
        )
      )
      ResourceRequests.read("none ./mill shutdown\nbuild 4Gi 2\n") ==>
        Left(
          "line 2: want `<capacity> <memory> <cpu> <program> [<arg>…]` or `none <program> […]`"
        )
      ResourceRequests.Empty.requestOf(argv("./mill")) ==> None
    }
  }
}
