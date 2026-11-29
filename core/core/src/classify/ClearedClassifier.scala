package grit.core.classify

import grit.core.place.Service
import grit.core.route.{Routed, Uncleared}
import grit.core.visibility.{Classification, Clearances, Label, Party, Visibility}

/** The deployment's classifier behind its clearance check (ADR 0031): its states go to one
  * service, cleared like any party, as the deployment's visibility declares. A capability
  * shared like the classifier it holds.
  */
sealed trait ClearedClassifier extends caps.SharedCapability {

  /** What its calls' ledger rows record as their upstream: its service's place, written
    * `service:{name}`, which no model's upstream can be ([[grit.core.model.Upstream.of]] refuses
    * `:`); `None` for [[ClearedClassifier.none]]. The classifier in force when a row is
    * recorded, which for the turn's is its record step's.
    */
  def upstream: Option[String]

  /** Why there is no classifier: `Some` only for [[ClearedClassifier.none]], with its reason. */
  def missing: Option[String]

  /** The classifier to ask about what was read under `routed`; `Left` when its service is not
    * cleared for `routed`, and then nothing may be sent to it.
    */
  def at(routed: Routed): Either[Uncleared, Classifier^]

  /** The classifier to ask about a tool call made at `classification`, by a site outside any
    * transaction; `Left` when its service is not cleared for it under `clearances`, and then
    * nothing may be sent to it.
    */
  def at(classification: Classification, clearances: Clearances): Either[Uncleared, Classifier^]

  /** The classifier to ask at a site that knows no classification of what it sends, as an edge
    * judging a tool call: `Left`, naming the first label its service is not cleared for, unless
    * it is cleared for every label `visibility` declares ([[Visibility.labels]]); then nothing
    * may be sent to it.
    */
  def everywhere(visibility: Visibility): Either[Uncleared, Classifier^]

  /** [[at]]'s classifier; when that is `Left`, one that answers every call `Unavailable` at
    * once, naming its service and the classification, and sends nothing: what a site whose
    * fallback is the classifier's unavailable path asks.
    */
  final def asking(routed: Routed): Classifier^ = at(routed) match {
    case Right(classifier) => classifier
    case Left(uncleared) => unavailable(uncleared)
  }

  /** What [[asking]] asks in this one's place when it is not cleared for `uncleared`. */
  protected def unavailable(uncleared: Uncleared): Classifier
}

object ClearedClassifier {

  /** `classifier`, whose states go to `service`. */
  def of(service: Service, classifier: Classifier^): ClearedClassifier^ =
    new Of(service, classifier)

  /** No classifier: every call `Unavailable` with `why`. */
  def none(why: String): ClearedClassifier = new None(why)

  private final class Of(service: Service, classifier: Classifier^) extends ClearedClassifier {
    def upstream: Option[String] = Some(service.place.written)
    def missing: Option[String] = scala.None
    def at(routed: Routed): Either[Uncleared, Classifier^] =
      if (routed.clears(Party.Service(service))) Right(classifier)
      else Left(Uncleared(routed.classification.label))
    def at(
        classification: Classification,
        clearances: Clearances
    ): Either[Uncleared, Classifier^] =
      if (clearances.clears(Party.Service(service), classification)) Right(classifier)
      else Left(Uncleared(classification.label))
    def everywhere(visibility: Visibility): Either[Uncleared, Classifier^] = {
      val clearance = visibility.clearances.of(Party.Service(service))
      visibility.labels.find(!clearance.dominates(_)).map(Uncleared(_)).toLeft(classifier)
    }
    protected def unavailable(uncleared: Uncleared): Classifier =
      Classifier.none(
        s"its service, ${service.place.written}, is not cleared for what was read, " +
          Label.shown(uncleared.classification)
      )
  }

  private final class None(why: String) extends ClearedClassifier {
    def upstream: Option[String] = scala.None
    def missing: Option[String] = Some(why)
    def at(routed: Routed): Either[Uncleared, Classifier^] = Right(Classifier.none(why))
    def at(
        classification: Classification,
        clearances: Clearances
    ): Either[Uncleared, Classifier^] = Right(Classifier.none(why))
    def everywhere(visibility: Visibility): Either[Uncleared, Classifier^] =
      Right(Classifier.none(why))
    protected def unavailable(uncleared: Uncleared): Classifier = Classifier.none(why)
  }
}
