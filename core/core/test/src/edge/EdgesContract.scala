package grit.core.edge

import scala.concurrent.duration.*

import grit.core.id.{CallSlot, ConversationId, PrincipalId, TurnRef, TurnSeq}
import grit.core.message.Cost
import grit.core.place.{Directory, Namespace, Place}
import grit.core.prompt.{Fragment, Layer}
import grit.core.store.{Origin, StoreError, Tx}
import grit.core.tool.{Outcome, Retry, ToolName, ToolSet}
import grit.core.visibility.{
  Clearance,
  Cleared,
  Compartments,
  Label,
  Labelled,
  Level,
  Party,
  RoomLabels,
  TestLabels,
  Visibility
}
import grit.dbos.sql.TestTx

import utest.*

/** The contract every [[ToolRequests]], [[EdgeDirectory]] and [[Desk]] keeps together, run
  * against the in-memory fake in core and the SQL implementations in grit.dbos. Tests share
  * the database, so each uses places of its own.
  */
abstract class EdgesContract extends TestSuite {

  protected def requests: ToolRequests

  protected def directory: EdgeDirectory

  /** Runs `body` in one transaction, committed when it returns. */
  protected def transaction[A](body: (Tx^) ?=> A): A

  /** Runs `body` in one transaction opened at `clearance` under `visibility`, committed when it
    * returns.
    */
  protected def transaction[A](clearance: Clearance, visibility: Visibility)(
      body: (Tx^) ?=> A
  ): A

  /** A conversation requests may name, the same one for the same `name`. */
  protected def conversation(name: String): ConversationId

  /** A conversation of its own: the TUI session `name` in `directory` ([[Origin.Tui]]). */
  protected def session(directory: Directory, name: String): ConversationId

  /** A conversation of its own: the run `name` spawned by `parent`'s first turn
    * ([[Origin.Spawned]]).
    */
  protected def spawned(parent: ConversationId, name: String): ConversationId

  /** A call of `conversation`'s first turn recorded as `entry`, costing `usd` dollars, or
    * unpriced when `None`.
    */
  protected def recorded(conversation: ConversationId, entry: String, usd: Option[String]): Unit

  /** A live edge for [[PrincipalId.Local]] hosting `places`, with a desk of its own. */
  protected def desk(places: Set[Place]): Desk^

  /** Ends `desk`'s edge as a crash would: it is no longer live. */
  protected def kill(desk: Desk^): Unit

  private def place(name: String): Place =
    Place.of(Directory.of(s"/contract/$name").getOrElse(throw new java.lang.AssertionError(name)))

  private def request(
      name: String,
      index: Int,
      at: Place,
      retry: Retry = Retry.Rerun,
      permit: Permit = Permit.Free,
      destination: Option[Place] = None,
      of: Option[ConversationId] = None,
      classification: Label = Label.Public
  ): ToolRequest = {
    val turn = TurnRef(of.getOrElse(conversation(name)), TurnSeq.First)
    ToolRequest(
      CallSlot.of(turn, 0, index).getOrElse(throw new java.lang.AssertionError()),
      ToolRequest.Protocol,
      turn.conversationId,
      at,
      PrincipalId.Local,
      if (permit == Permit.Free) ToolName("read") else ToolName("write"),
      permit,
      retry,
      ujson.Obj("path" -> "a.txt"),
      Set.empty,
      destination,
      TestTx.classified(classification)
    )
  }

  private def service(name: String): Place = Place.under(Namespace.Service, Vector(name))

  private def slack(channel: String): Place = Place.under(Namespace.Slack, Vector("T", channel))

  private val confidentialTrial = Label.at(Level.Confidential, TestLabels.trial)

  /* A deployment labelling a confidential room, a public and a confidential channel to write
   * to, public services it trusts with nothing above public, and a restricted one it trusts
   * with its own label; every other place unplaced. */
  private val labelled: Visibility = (for {
    compartments <- Compartments.of(Vector(TestLabels.trial)).left.map(_.toString)
    rooms <- RoomLabels
      .of(
        Vector(
          slack("room") -> confidentialTrial,
          slack("general") -> Label.Public,
          slack("board") -> confidentialTrial,
          service("poster") -> Label.Public,
          service("printer") -> Label.Public,
          service("plotter") -> Label.Public,
          service("copier") -> Label.Public,
          service("wiki") -> Label.Public,
          service("vault") -> Label.at(Level.Restricted, TestLabels.trial)
        ),
        Labelled.Unmapped(Label.Public)
      )
      .left
      .map(_.written)
    v <- Visibility
      .of(
        compartments,
        rooms,
        Vector.empty,
        Vector.empty,
        Vector(
          Cleared(
            Party.Service(
              grit.core.place.Service.of("vault").getOrElse(throw new java.lang.AssertionError())
            ),
            Label.at(Level.Restricted, TestLabels.trial)
          )
        )
      )
      .left
      .map(_.toString)
  } yield v).fold(e => throw new java.lang.AssertionError(e), identity)

  /** A turn in the confidential room, asked by someone cleared for it. */
  private def inRoom[A](body: (Tx^) ?=> A): A =
    transaction(Clearance.inRoom(slack("room"), confidentialTrial, confidentialTrial), labelled)(
      body
    )

  private def dispatched(rs: ToolRequest*): Unit =
    transaction(requests.dispatch(rs.toVector)) ==> Right(())

  private def keys(
      listed: Either[DeskError, Vector[ToolRequest]]
  ): Either[DeskError, Vector[String]] =
    listed.map(_.map(_.slot.key))

  val tests = Tests {
    test("a dispatched request is open to a desk hosting its place, and to no other") {
      val here = place("open-here")
      val r = request("open", 0, here)
      val hosting = desk(Set(here))
      val elsewhere = desk(Set(place("open-elsewhere")))
      dispatched(r)
      (keys(hosting.open()), keys(elsewhere.open())) ==> (
        Right(Vector(r.slot.key)),
        Right(Vector())
      )
    }

    test(
      "a request the turn may not send is answered refused, naming the place and no label, and no desk opens it"
    ) {
      val poster = service("poster")
      val wiki = service("wiki")
      val vault = service("vault")
      def inTrial(index: Int, at: Place, destination: Option[Place] = None) =
        request("refused", index, at, destination = destination, classification = confidentialTrial)
      val down = inTrial(0, poster, Some(slack("general")))
      val unplaced = inTrial(1, poster, Some(slack("new")))
      val untrusted = inTrial(2, wiki)
      val above = inTrial(3, vault)
      val d = desk(Set(poster, wiki, vault))
      inRoom(requests.dispatch(Vector(down, unplaced, untrusted, above))) ==> Right(())
      keys(d.open()) ==> Right(Vector())
      Vector(down, unplaced, untrusted, above).map(r => transaction(requests.settle(r.slot))) ==>
        Vector(
          "may not write to slack:T/general",
          "may not write to slack:T/new",
          "may not send to service:wiki",
          "may not read from service:vault"
        ).map(why =>
          Right(RequestState.Answered(Outcome.Failed(s"Nothing was sent: this conversation $why.")))
        )
    }

    test(
      "a request dispatched at a routed classification above its transaction's floor is refused at that classification"
    ) {
      // The turn was routed confidential; what its transaction knows now is public, which may
      // send to either.
      val copier = service("copier")
      val sent = request("locked", 0, copier, classification = confidentialTrial)
      val written = request(
        "locked",
        1,
        copier,
        destination = Some(slack("general")),
        classification = confidentialTrial
      )
      val d = desk(Set(copier))
      transaction(Clearance.of(Label.Public), labelled)(
        requests.dispatch(Vector(sent, written))
      ) ==> Right(())
      keys(d.open()) ==> Right(Vector())
      Vector(sent, written).map(r => transaction(requests.settle(r.slot))) ==>
        Vector("may not send to service:copier", "may not write to slack:T/general").map(why =>
          Right(RequestState.Answered(Outcome.Failed(s"Nothing was sent: this conversation $why.")))
        )
    }

    test(
      "a request is made under its slot's key once dispatched, whatever it stands at; no other is"
    ) {
      val r = request("made", 0, place("made-here"))
      val other = request("made", 1, place("made-here"))
      val before = transaction(requests.made(r.slot))
      dispatched(r)
      (before, transaction(requests.made(r.slot)), transaction(requests.made(other.slot))) ==> (
        Right(false),
        Right(true),
        Right(false)
      )
    }

    test("a request the turn may send is open, with its destination") {
      val printer = service("printer")
      val r = request(
        "permitted",
        0,
        printer,
        destination = Some(slack("board")),
        classification = confidentialTrial
      )
      val d = desk(Set(printer))
      inRoom(requests.dispatch(Vector(r))) ==> Right(())
      d.open().map(_.map(q => (q.slot.key, q.destination))) ==>
        Right(Vector((r.slot.key, Some(slack("board")))))
    }

    test("a request dispatched at a routed classification is read back by a desk at it") {
      // Neither public nor what a request holding none reads as: the one it was made at.
      val plotter = service("plotter")
      val r = request(
        "routed",
        0,
        plotter,
        destination = Some(slack("board")),
        classification = confidentialTrial
      )
      val d = desk(Set(plotter))
      inRoom(requests.dispatch(Vector(r))) ==> Right(())
      d.open().map(_.map(q => (q.slot.key, q.classification.label))) ==>
        Right(Vector((r.slot.key, confidentialTrial)))
    }

    test(
      "a request whose destination is its workspace, a change of it, is open with that destination"
    ) {
      val here = place("changed")
      val r = request("changed", 0, here, destination = Some(here))
      val d = desk(Set(here))
      // Under the shipped labels, where a directory is public and so written to.
      transaction(Clearance.of(Label.Public), Visibility.Shipped)(
        requests.dispatch(Vector(r))
      ) ==> Right(())
      d.open().map(_.map(q => (q.slot.key, q.destination))) ==>
        Right(Vector((r.slot.key, Some(here))))
    }

    test("the first claim wins, and a second claim of it is refused") {
      val here = place("claim")
      val r = request("claim", 0, here)
      val one = desk(Set(here))
      val two = desk(Set(here))
      dispatched(r)
      (one.claim(r), two.claim(r)) ==> (Right(true), Right(false))
      keys(one.open()) ==> Right(Vector())
    }

    test(
      "a desk reads what a claimed request's run spent, with every run spawned from it at any depth, and of no request it did not claim"
    ) {
      val at = place("spends")
      val root = conversation("spends")
      val child = spawned(root, "child")
      val grandchild = spawned(child, "grandchild")
      val other = conversation("spends-other")
      val unpriced = spawned(other, "unpriced")
      recorded(root, "spends-root", Some("0.001"))
      recorded(child, "spends-child", Some("0.002"))
      recorded(grandchild, "spends-grandchild", Some("0.004"))
      recorded(other, "spends-other", Some("0.1"))
      recorded(unpriced, "spends-unpriced", None)
      val r = request("spends", 0, at, of = Some(root))
      val o = request("spends", 1, at, of = Some(other))
      val one = desk(Set(at))
      val two = desk(Set(at))
      dispatched(r, o)
      val before = one.spent(r)
      (one.claim(r), one.claim(o)) ==> (Right(true), Right(true))
      (before, one.spent(r), one.spent(o), two.spent(r)) ==> (
        Right(None),
        Right(Some(Cost.Exact(BigDecimal("0.007")))),
        Right(Some(Cost.AtLeast(BigDecimal("0.1")))),
        Right(None)
      )
    }
    test("a desk reads the origin of a request its session claimed, and of no other") {
      val at = place("origins")
      val dir = Directory.of("/contract/origins").getOrElse(throw new java.lang.AssertionError())
      val r = request("origins", 0, at, of = Some(session(dir, "origins")))
      val one = desk(Set(at))
      val two = desk(Set(at))
      dispatched(r)
      val before = one.origin(r)
      one.claim(r) ==> Right(true)
      (before, one.origin(r), two.origin(r)) ==>
        (Right(None), Right(Some(Origin.Tui(dir, "origins"))), Right(None))
    }

    test("dispatching a key again keeps the first request") {
      val here = place("again")
      val r = request("again", 0, here)
      dispatched(r, r.copy(arguments = ujson.Obj("path" -> "b.txt")))
      desk(Set(here)).open().map(_.map(_.arguments)) ==> Right(Vector(ujson.Obj("path" -> "a.txt")))
    }

    test("settle expires an unclaimed request, which can then not be claimed") {
      val here = place("expire")
      val r = request("expire", 0, here)
      val d = desk(Set(here))
      dispatched(r)
      transaction(requests.settle(r.slot)) ==> Right(RequestState.Expired)
      d.claim(r) ==> Right(false)
    }

    test("settle leaves a claimed request claimed, and gives an answered one's outcome") {
      val here = place("settle")
      val claimed = request("settle", 0, here)
      val answered = request("settle", 1, here)
      val d = desk(Set(here))
      dispatched(claimed, answered)
      (d.claim(claimed), d.claim(answered)) ==> (Right(true), Right(true))
      d.answer(answered.slot, Outcome.Done("text")) ==> Right(true)
      transaction(requests.settle(claimed.slot)) ==> Right(RequestState.Claimed)
      transaction(requests.settle(answered.slot)) ==> Right(
        RequestState.Answered(Outcome.Done("text"))
      )
    }

    test("abandon expires a claimed request, and its edge's answer then fails") {
      val here = place("abandon")
      val r = request("abandon", 0, here)
      val d = desk(Set(here))
      dispatched(r)
      d.claim(r) ==> Right(true)
      transaction(requests.abandon(r.slot)) ==> Right(RequestState.Expired)
      d.answer(r.slot, Outcome.Done("late")) ==> Right(false)
      transaction(requests.settle(r.slot)) ==> Right(RequestState.Expired)
    }

    test("abandon keeps an answer that came first") {
      val here = place("abandon-answered")
      val r = request("abandon-answered", 0, here)
      val d = desk(Set(here))
      dispatched(r)
      d.claim(r) ==> Right(true)
      d.answer(r.slot, Outcome.Done("first")) ==> Right(true)
      transaction(requests.abandon(r.slot)) ==> Right(RequestState.Answered(Outcome.Done("first")))
    }

    test("a key no request has is Invalid to settle and to answered, naming it") {
      val slot = request("none", 9, place("none")).slot
      transaction(requests.settle(slot)) ==>
        Left(StoreError.Invalid(s"no tool request ${slot.key}"))
      transaction(requests.answered(slot)) ==>
        Left(StoreError.Invalid(s"no tool request ${slot.key}"))
    }

    test("answered is an answered request's outcome, and None while open, claimed or expired") {
      val here = place("answered")
      val open = request("answered", 0, here)
      val claimed = request("answered", 1, here)
      val answered = request("answered", 2, here)
      val expired = request("answered", 3, here)
      val d = desk(Set(here))
      dispatched(open, claimed, answered, expired)
      (d.claim(claimed), d.claim(answered)) ==> (Right(true), Right(true))
      d.answer(answered.slot, Outcome.Done("text")) ==> Right(true)
      transaction(requests.settle(expired.slot)) ==> Right(RequestState.Expired)
      Vector(open, claimed, answered, expired).map(r => transaction(requests.answered(r.slot))) ==>
        Vector(Right(None), Right(None), Right(Some(Outcome.Done("text"))), Right(None))
    }

    test("an orphan declared Interrupt is answered Interrupted, and never run again") {
      val here = place("orphan-interrupt")
      // A free tool that interrupts: a rule read from the permit, not the retry, fails here.
      val r = request("orphan-interrupt", 0, here, Retry.Interrupt, Permit.Free)
      val dead = desk(Set(here))
      dispatched(r)
      dead.claim(r) ==> Right(true)
      kill(dead)
      val next = desk(Set(here))
      keys(next.orphans()) ==> Right(Vector())
      transaction(requests.settle(r.slot)) ==> Right(RequestState.Answered(Outcome.Interrupted))
    }

    test(
      "an orphan declared Rerun is claimed again by the edge that finds it, never open between"
    ) {
      val here = place("orphan-rerun")
      // A gated tool that reruns: a rule read from the permit, not the retry, fails here.
      val r = request("orphan-rerun", 0, here, Retry.Rerun, Permit.Approved)
      val dead = desk(Set(here))
      dispatched(r)
      dead.claim(r) ==> Right(true)
      kill(dead)
      val next = desk(Set(here))
      val bystander = desk(Set(here))
      keys(next.orphans()) ==> Right(Vector(r.slot.key))
      keys(bystander.open()) ==> Right(Vector())
      transaction(requests.settle(r.slot)) ==> Right(RequestState.Claimed)
      next.answer(r.slot, Outcome.Done("again")) ==> Right(true)
    }

    test("a live edge's own claims are not orphans") {
      val here = place("not-orphan")
      val r = request("not-orphan", 0, here, Retry.Interrupt)
      val live = desk(Set(here))
      dispatched(r)
      live.claim(r) ==> Right(true)
      keys(desk(Set(here)).orphans()) ==> Right(Vector())
      transaction(requests.settle(r.slot)) ==> Right(RequestState.Claimed)
    }

    // Pins a known gap, not a wanted behaviour (SqlDesk.claim's note): once a claim requires
    // its edge's lock, this turns into a killed desk's claim refused.
    test("a desk's claim does not ask whether its edge is live: a killed desk's claim wins") {
      val here = place("claim-killed")
      val r = request("claim-killed", 0, here)
      val gone = desk(Set(here))
      dispatched(r)
      kill(gone)
      gone.claim(r) ==> Right(true)
      transaction(requests.settle(r.slot)) ==> Right(RequestState.Claimed)
    }

    test("serving names what the live edge offers in a place, and nothing once it is gone") {
      val here = place("serving")
      val tools = ToolSet
        .of(Vector(ToolSet.Entry(ToolName("read"), "Reads.", ujson.Obj(), false, Retry.Rerun)))
        .getOrElse(ToolSet.Empty)
      val file = Fragment(
        Layer.Place,
        "/contract/serving/AGENTS.md",
        "Instructions from /contract/serving/AGENTS.md:\n\nBe brief."
      )
      val d = desk(Set(here))
      d.advertise(here, tools, Vector(file)) ==> Right(())
      transaction(directory.serving(here)).map(_.map(a => (a.edge, a.tools, a.instructions))) ==>
        Right(Some((d.registration.edge, tools.id, Vector(file.id))))
      kill(d)
      transaction(directory.serving(here)) ==> Right(None)
    }

    test(
      "await is false when nothing arrives within its wait, and true once a request is dispatched to its place"
    ) {
      val here = place("await")
      val r = request("await", 0, here)
      val d = desk(Set(here))
      val began = System.nanoTime()
      d.await(200.millis) ==> false
      val waited = (System.nanoTime() - began).nanos
      assert(waited >= 200.millis)
      dispatched(r)
      d.await(10.seconds) ==> true
    }

    // A server answers each request on a thread of its own, so a desk is answered from many
    // threads at once: every answer is kept, none overwritten by another's.
    test("answers a desk gives from many threads at once are each kept") {
      val here = place("together")
      val d = desk(Set(here))
      val rs = (0 until 64).map(i => request("together", i, here))
      dispatched(rs*)
      rs.map(d.claim) ==> rs.map(_ => Right(true))
      val go = new java.util.concurrent.CountDownLatch(1)
      val threads = rs.zipWithIndex.map { (r, i) =>
        Thread.ofPlatform().start { () =>
          go.await()
          val _ = d.answer(r.slot, Outcome.Done(s"$i"))
        }
      }
      go.countDown()
      threads.foreach(_.join())
      rs.map(r => transaction(requests.answered(r.slot))) ==>
        rs.indices.map(i => Right(Some(Outcome.Done(s"$i"))))
    }
  }
}
