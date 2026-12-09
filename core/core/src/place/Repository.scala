package grit.core.place

/** A declared repository's place, `repository:{name}`, `name` as a [[Service]]'s. */
final case class Repository private (name: String) {
  def place: Place = Place.under(Namespace.Repository, Vector(name))

  /** `repository:{name}/{work}`. */
  def run(work: WorkName): Place =
    Place.under(Namespace.Repository, Vector(name, WorkName.value(work)))
}

object Repository {

  /** `name`'s repository, or why not, naming the rule it breaks. */
  def of(name: String): Either[String, Repository] =
    Service.named("a repository's name", name).map(new Repository(_))
}
