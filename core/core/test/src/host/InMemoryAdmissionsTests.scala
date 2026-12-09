package grit.core.host

object InMemoryAdmissionsTests extends AdmissionsContract {
  protected def make(machine: Allocatable): Admissions^ = new InMemoryAdmissions(machine)
}
