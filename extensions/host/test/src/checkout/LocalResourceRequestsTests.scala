package grit.host.checkout

import java.nio.file.{Files, Path}

import grit.core.host.{HostError, ResourceRequests}

import utest.*

object LocalResourceRequestsTests extends TestSuite {

  /** A fresh checkout, holding `requests` as its `.grit/requests` when given. */
  private def inCheckout[A](requests: Option[String])(body: Path => A): A = {
    val dir = Files.createTempDirectory("grit-requests").toRealPath()
    try {
      requests.foreach { text =>
        Files.createDirectories(dir.resolve(".grit"))
        Files.writeString(dir.resolve(".grit/requests"), text)
      }
      body(dir)
    } finally Files.walk(dir).sorted(java.util.Comparator.reverseOrder()).forEach(Files.delete)
  }

  val tests = Tests {
    test("no file, Empty; a bad file Failed naming path and line") {
      inCheckout(None)(root => LocalResourceRequests.at(root)) ==> Right(ResourceRequests.Empty)
      inCheckout(Some("# requests\nbuild 4Gi ./mill\n"))(root =>
        LocalResourceRequests.at(root)
      ) ==> Left(
        HostError.Failed(
          ".grit/requests: line 2: want `<capacity> <memory> <cpu> <program> [<arg>…]` or `none <program> […]`"
        )
      )
    }
  }
}
