package grit.core.host

import utest.*

/** [[Amount.of]]: what memory and cpu read as, and what is refused, naming the part. */
object AmountTests extends TestSuite {

  private def parts(a: Either[String, Amount]): Either[String, (Long, Long)] =
    a.map(x => (x.mebibytes, x.millicores))

  val tests = Tests {
    test(
      "memory in whole Gi or Mi and cpu in cores or millicores read; any other part is refused, naming it"
    ) {
      val read = Vector(Amount.of("12Gi", "8"), Amount.of("512Mi", "500m")).map(parts)
      read ==> Vector(Right((12288L, 8000L)), Right((512L, 500L)))
      val refused = Vector("12G", "-1Gi", "1.5Gi").map(m => Amount.of(m, "1"))
      refused ==> Vector("12G", "-1Gi", "1.5Gi").map(m =>
        Left(s"memory `$m` is not a whole number of Mi or Gi, as `512Mi` or `12Gi`")
      )
      Amount.of("1Gi", "1.5") ==>
        Left("cpu `1.5` is not a whole number of cores or millicores, as `8` or `500m`")
    }
    test("written gives whole Gi and cores where it can, Mi and millicores otherwise") {
      Vector(Amount.of("12Gi", "8"), Amount.of("1536Mi", "500m")).map(_.map(Amount.written)) ==>
        Vector(Right("12Gi 8"), Right("1536Mi 500m"))
    }
  }
}
