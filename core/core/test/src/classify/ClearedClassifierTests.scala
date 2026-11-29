package grit.core.classify

import grit.core.message.{Tokens, Usage}
import grit.core.place.Service
import grit.core.route.Routed
import grit.core.visibility.*
import grit.dbos.sql.TestTx

import utest.*

/** The deployment's classifier asked only about what its service is cleared for (ADR 0031). */
object ClearedClassifierTests extends TestSuite {

  private final case class Note(text: String)
  private given StateJson[Note] = StateJson.instance(n => ujson.Obj("note" -> n.text))

  private val urgent = Ask.yesNo[Note]("Is `note` urgent?", None, None)

  /** Answers yes to every call, counting them. */
  private final class Counting extends Classifier {
    // A counter only the test's assertions read; the classifier bumps it on the test's own thread.
    @caps.unsafe.untrackedCaptures
    var calls = 0
    protected def answer(
        state: ujson.Value,
        questions: Vector[Question]
    ): Either[ClassifierError, Answers] = {
      calls = calls + 1
      Right(
        Answers(
          Vector(Answer.YesNo(1.0)),
          Usage(Tokens.Zero, Tokens.Zero, Tokens.Zero, None),
          "jev"
        )
      )
    }
  }

  private val jev = Service.of("jev").fold(e => throw new java.lang.AssertionError(e), identity)
  private val internal = Label.at(Level.Internal)

  /** The jev service cleared for internal. */
  private val visibility: Visibility = {
    val rooms: Labeller[Room] = new Labeller[Room] {
      def label(item: Room): Labelled = Labelled.Unmapped(Label.Public)
      def requires: Vector[Compartment] = Vector.empty
    }
    Visibility
      .of(
        Compartments
          .of(Vector.empty)
          .fold(c => throw new java.lang.AssertionError(c.toString), identity),
        rooms,
        Vector.empty,
        Vector.empty,
        Vector(Cleared(Party.Service(jev), internal))
      )
      .fold(e => throw new java.lang.AssertionError(e.toString), identity)
  }

  private def routedAt(floor: Label): Routed =
    Routed.of(using TestTx.fake(Clearance.of(floor), visibility))

  val tests = Tests {
    test(
      "asked where no classification is known, a classifier is cleared only when its service is for every declared label, else Uncleared at the first it is not"
    ) {
      def at(jevCleared: Label): Visibility = {
        val rooms = RoomLabels
          .of(
            Vector(
              grit.core.place.Place
                .read("slack:acme")
                .fold(e => throw new java.lang.AssertionError(e), identity) -> internal
            ),
            Labelled.Mapped(Label.Public)
          )
          .fold(p => throw new java.lang.AssertionError(p.toString), identity)
        Visibility
          .of(
            Compartments
              .of(Vector.empty)
              .fold(c => throw new java.lang.AssertionError(c.toString), identity),
            rooms,
            Vector.empty,
            Vector.empty,
            Vector(Cleared(Party.Service(jev), jevCleared))
          )
          .fold(e => throw new java.lang.AssertionError(e.toString), identity)
      }
      val inner = new Counting
      val cleared = ClearedClassifier.of(jev, inner)
      def model(v: Visibility) = cleared.everywhere(v) match {
        case Right(c) => Right(c.ask(Note("x"), urgent).map(_.model))
        case Left(u) => Left(u)
      }
      (model(at(internal)), model(at(Label.Public)), model(visibility)) ==> (
        Right(Right("jev")),
        Left(grit.core.route.Uncleared(internal)),
        Left(grit.core.route.Uncleared(Label.at(Level.Restricted)))
      )
    }

    test("a classifier whose service is cleared for what was read is asked") {
      val inner = new Counting
      val cleared = ClearedClassifier.of(jev, inner)
      val asked = Vector(Label.Public, internal).map(l =>
        cleared.at(routedAt(l)) match {
          case Right(c) => Right(c.ask(Note("x"), urgent).map(_.model))
          case Left(u) => Left(u)
        }
      )
      (asked, inner.calls) ==> (Vector(Right(Right("jev")), Right(Right("jev"))), 2)
    }

    test(
      "asked about a call made at a classification, a classifier is cleared only when its service is for it, else Uncleared at it and not called"
    ) {
      val inner = new Counting
      val cleared = ClearedClassifier.of(jev, inner)
      val restricted = Label.at(Level.Restricted)
      val asked = Vector(internal, restricted, Label.Unmapped).map(l =>
        cleared.at(TestTx.classified(l), visibility.clearances) match {
          case Right(c) => Right(c.ask(Note("x"), urgent).map(_.model))
          case Left(u) => Left(u)
        }
      )
      (asked, inner.calls) ==> (
        Vector(
          Right(Right("jev")),
          Left(grit.core.route.Uncleared(restricted)),
          Left(grit.core.route.Uncleared(Label.Unmapped))
        ),
        1
      )
    }

    test("asking at exactly the label its service is cleared for calls the classifier") {
      val inner = new Counting
      val asked = ClearedClassifier.of(jev, inner).asking(routedAt(internal))
      (asked.ask(Note("x"), urgent).map(_.model), inner.calls) ==> (Right("jev"), 1)
    }

    test(
      "a classifier whose service is not cleared for what was read is Uncleared at the classification, asked in its place Unavailable naming both, and is not called"
    ) {
      val inner = new Counting
      val restricted = Label.at(Level.Restricted)
      val cleared = ClearedClassifier.of(jev, inner)
      (
        cleared.at(routedAt(restricted)).left.map(_.classification),
        cleared.asking(routedAt(restricted)).ask(Note("x"), urgent)
      ) ==> (
        Left(restricted),
        Left(
          ClassifierError.Unavailable(
            "its service, service:jev, is not cleared for what was read, " +
              Label.shown(restricted)
          )
        )
      )
      inner.calls ==> 0
    }

    test("no classifier answers Unavailable with its reason, and records no upstream") {
      val none = ClearedClassifier.none("topics are off")
      (none.asking(routedAt(Label.Public)).ask(Note("x"), urgent), none.upstream) ==>
        (Left(ClassifierError.Unavailable("topics are off")), None)
    }

    test("a cleared classifier's upstream is its service, written `service:<name>`") {
      ClearedClassifier.of(jev, new Counting).upstream ==> Some("service:jev")
    }
  }
}
