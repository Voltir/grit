package grit.mcp.analytics

import grit.std.collect.Collect

/** A GA4 property's id: its digits. */
opaque type PropertyId = String

object PropertyId {

  /** `text` as an id, or why not: empty, or not all digits. */
  def of(text: String): Either[String, PropertyId] =
    if (text.nonEmpty && text.forall(c => c >= '0' && c <= '9')) Right(text)
    else Left(s"A property's id is its digits, as Google Analytics shows it; \"$text\" is not.")

  def value(id: PropertyId): String = id

  given CanEqual[PropertyId, PropertyId] = CanEqual.derived
}

/** A name a deployment gives a property: lower-case letters, digits and `-`, 1 to 40 of them. */
opaque type PropertyName = String

object PropertyName {

  /** `text` as a name, or why not, in plain words. */
  def of(text: String): Either[String, PropertyName] =
    if (
      text.nonEmpty && text.length <= Longest &&
      text.forall(c => (c >= 'a' && c <= 'z') || (c >= '0' && c <= '9') || c == '-')
    ) Right(text)
    else
      Left(
        s"A property's name is 1 to $Longest lower-case letters, digits or dashes; \"$text\" is not."
      )

  /** The longest name: 40 characters. */
  private val Longest: Int = 40

  def value(name: PropertyName): String = name

  given CanEqual[PropertyName, PropertyName] = CanEqual.derived
}

/** A dimension's API name, as a property's metadata lists it (`pagePath`,
  * `customEvent:crawler`).
  */
opaque type Dimension = String

object Dimension {

  /** `text` as a name, or why not: empty, over 200 characters, or holding a space. Whether a
    * property offers it is [[Asked.of]]'s check.
    */
  def of(text: String): Either[String, Dimension] = Names.named("dimension", text)

  def value(d: Dimension): String = d

  given CanEqual[Dimension, Dimension] = CanEqual.derived
}

/** A metric's API name, as a property's metadata lists it (`activeUsers`). */
opaque type Metric = String

object Metric {

  /** `text` as a name, or why not: empty, over 200 characters, or holding a space. Whether a
    * property offers it is [[Asked.of]]'s check.
    */
  def of(text: String): Either[String, Metric] = Names.named("metric", text)

  def value(m: Metric): String = m

  given CanEqual[Metric, Metric] = CanEqual.derived
}

/** What a dimension's and a metric's names share. */
private object Names {

  /** The longest field name: 200 characters. */
  private val Longest: Int = 200

  /** `text` as the name of a `kind` of field, or why not. */
  def named(kind: String, text: String): Either[String, String] =
    if (text.isEmpty) Left(s"A $kind's name is empty.")
    else if (text.exists(_.isWhitespace)) Left(s"A $kind's name holds no space; \"$text\" does.")
    else if (text.length > Longest)
      Left(s"A $kind's name is at most $Longest characters; this is ${text.length}.")
    else Right(text)
}

/** A field the deployment declares meaningful on a property, glossed for the model when its name
  * alone does not say what it holds, as a custom one's does not.
  */
final case class Meant[F <: Dimension | Metric](field: F, gloss: Option[String]) derives CanEqual

object Meant {

  /** `field` with its gloss. */
  def apply[F <: Dimension | Metric](field: F, gloss: String): Meant[F] = Meant(field, Some(gloss))

  /** `field` named alone. */
  def plain[F <: Dimension | Metric](field: F): Meant[F] = Meant(field, None)
}

/** A property a deployment declares. */
final case class Property(
    name: PropertyName,
    id: PropertyId,
    holds: String,
    dimensions: Vector[Meant[Dimension]],
    metrics: Vector[Meant[Metric]]
) derives CanEqual

/** The declared properties: at least one, their names distinct. */
opaque type Properties = (Property, Vector[Property])

object Properties {

  /** `declared` as the properties, or why not, in plain words. */
  def of(declared: Seq[Property]): Either[String, Properties] =
    Collect.firstRepeat(declared.map(_.name)) match {
      case Some(name) => Left(s"Two properties are named $name; each needs a name of its own.")
      case None =>
        declared.headOption
          .map(first => (first, declared.toVector.drop(1)))
          .toRight("No property is declared.")
    }

  /** A property with the menu of an ordinary web property. */
  def web(name: PropertyName, id: PropertyId, holds: String): Property =
    Property(
      name,
      id,
      holds,
      Vector(
        "date",
        "pagePath",
        "pageTitle",
        "sessionSourceMedium",
        "country",
        "deviceCategory"
      ).map(Meant.plain),
      Vector("screenPageViews", "activeUsers", "sessions", "engagementRate", "eventCount")
        .map(Meant.plain)
    )

  extension (p: Properties) {
    def first: Property = p._1

    def rest: Vector[Property] = p._2

    /** [[first]], then [[rest]]. */
    def all: Vector[Property] = p._1 +: p._2

    def named(name: PropertyName): Option[Property] = all.find(_.name == name)
  }
}
