package grit.dbos.engine

import java.util.concurrent.CountDownLatch
import java.util.concurrent.atomic.AtomicReference

import scala.annotation.unused
import scala.concurrent.duration.*
import scala.util.Using

import grit.core.act.Delegated
import grit.core.agent.SubagentFixtures.{coder, coding, ok, subagent}
import grit.core.agent.{BranchState, Subagents, WorkBrief}
import grit.core.durable.Durable
import grit.core.edge.{BranchRequest, EdgeSpawns, EdgeWatch, OutcomeJson, Permit, ToolRequest}
import grit.core.id.{ConversationId, PrincipalId, SourceId, TurnRef, TurnSeq, WorkflowId}
import grit.core.identity.TestAccounts
import grit.core.inbox.{InboxError, NextTurn, TurnEnding}
import grit.core.message.Message
import grit.core.place.{Repository, WorkName}
import grit.core.store.{Origin, Tx, WentOn}
import grit.core.tool.Retry
import grit.core.visibility.{Integrity, Label, Level}
import grit.dbos.sql.{LiveDb, SqlToolRequests, TestPostgres}

import utest.*

/** [[SqlSpawns]] on a live engine: where a run an edge starts is queued, who may read it, and how
  * soon its status hears its turn end.
  */
object SqlSpawnsTests extends TestSuite {

  private val ana = TestAccounts.account("task:ana-sql-spawns")
  private val bo = TestAccounts.account("task:bo-sql-spawns")

  /** `grit`, the repository [[LiveEngine.Pinned]] holds on the laptop. */
  private val held = ok(Repository.of("grit"))

  /** One coding type, `coder`, working in `repository`. */
  private def coders(repository: Repository): Subagents =
    ok(
      Subagents.of(
        Vector(ok(subagent(coder, coding.copy(repository = repository), Integrity.WritesOut)))
      )
    )

  /** The word of how each run ended, by its turn, as [[ending]] saw it. */
  private val endedAs = new java.util.concurrent.ConcurrentHashMap[TurnRef, String]()

  /** What an ended run comes to here: `Failed`, how it ended kept in [[endedAs]]. */
  private def ending(
      child: TurnRef,
      @unused cap: grit.core.message.SpendCap,
      ended: TurnEnding,
      @unused reply: grit.core.inbox.SpawnReply,
      @unused spent: grit.core.message.Cost,
      @unused branch: Option[grit.core.agent.BranchState]
  ): Delegated = {
    val _ = endedAs.put(child, TurnEnding.word(ended))
    Delegated.Failed(child, Delegated.Why.Unfinished)
  }

  private def spawnsOn(engine: Engine^, repository: Repository): EdgeSpawns^ =
    engine.spawns(coders(repository), Set(repository), ending)

  private def asked(name: String, brief: String, check: Option[grit.core.host.Argv]): WorkBrief =
    WorkBrief(coder, ok(WorkName.of(name)), brief, check)

  private def noClose(id: WorkflowId)(using @unused d: Durable^): String = WorkflowId.value(id)

  private def turnOf(id: WorkflowId): TurnRef = WorkflowId.value(id).split(':') match {
    case Array(c, s) => TurnRef(ConversationId(c), TurnSeq(s.toLong))
    case _ => throw new java.lang.AssertionError(s"no turn: $id")
  }

  val tests = Tests {
    test(
      "a run is queued on its repository machine's queue, Waiting there with its age; a rerun is the same run"
    ) {
      val config = TestPostgres.freshDatabase("spawns_queued")
      val engine = LiveEngine.open(config, "test", machines = LiveEngine.Pinned)
      try {
        engine.launch(
          noClose,
          noClose,
          noClose,
          noClose,
          noClose,
          LiveEngine.Unplaced,
          Vector.empty
        )
        val spawns = spawnsOn(engine, held)
        val before = java.time.Instant.now()
        val first =
          spawns.start(ana, Integrity.Member, asked("w-queued", "Fix the typo.", None))
        val again =
          spawns.start(ana, Integrity.Member, asked("w-queued", "Fix the typo.", None))
        val origin = first.fold(e => throw new java.lang.AssertionError(e), identity)
        val stood = spawns.status(ana, origin, Duration.Zero)
        val bound = java.time.Duration.between(before, java.time.Instant.now()).toMillis.millis
        val (turn, aged) = stood match {
          case Delegated.Waiting(child, waited) =>
            (child, waited >= Duration.Zero && waited <= bound)
          case other => throw new java.lang.AssertionError(other)
        }
        (
          first == again,
          origin.room == held.place,
          LiveEngine.queued(config, turn.workflowId).map(q => (q._1, q._2)),
          aged
        ) ==> (true, true, Some(("turns-laptop", "ENQUEUED")), true)
      } finally engine.close()
    }

    test(
      "a name begun by a message, or through another account, is refused in the same words, never saying who holds it"
    ) {
      val engine = LiveEngine.open(TestPostgres.freshDatabase("spawns_taken"), "test")
      try {
        val spawns = spawnsOn(engine, held)
        val said = Origin.Work(held, ok(WorkName.of("w-said")))
        val _ = engine.inbox
          .ingest(said, SourceId("w"), Message.User("fix it"), ana, None)
          .fold(e => throw new java.lang.AssertionError(e), identity)
        val _ = spawns.start(ana, Integrity.Member, asked("w-anas", "Fix the typo.", None))
        (
          spawns.start(ana, Integrity.Member, asked("w-said", "Fix it.", None)),
          spawns.start(bo, Integrity.Member, asked("w-anas", "Fix it.", None))
        ) ==> (
          Left(Delegated.Unspawned(InboxError.Taken)),
          Left(Delegated.Unspawned(InboxError.Taken))
        )
      } finally engine.close()
    }

    test(
      "a check its type's allowlist does not permit is refused Unlisted at start, recording nothing"
    ) {
      val engine = LiveEngine.open(TestPostgres.freshDatabase("spawns_unlisted"), "test")
      try {
        val spawns = spawnsOn(engine, held)
        val unlisted = ok(grit.core.host.Argv.of("sh", "-c", "git status"))
        val named = ok(WorkName.of("w-unlisted"))
        (
          spawns.start(
            ana,
            Integrity.Member,
            WorkBrief(coder, named, "Fix the typo.", Some(unlisted))
          ),
          spawns.status(ana, new Origin.Work(held, named), Duration.Zero)
        ) ==> (
          Left(Delegated.Refused(grit.core.act.Delegation.Refused.Unlisted(unlisted))),
          Delegated.Unspawned(EdgeSpawns.NoRun)
        )
      } finally engine.close()
    }

    test(
      "a status of another's run, of none, or asked by an account no person is linked to, is Unspawned in the same words"
    ) {
      val engine = LiveEngine.open(TestPostgres.freshDatabase("spawns_theirs"), "test")
      try {
        // Bo is a person of his own, so his status is refused as not his, not as unlinked.
        engine.jot.write(grit.core.visibility.Subject.Public)(
          engine.principals.name(bo, "Bo")
        ) ==> Right(())
        val spawns = spawnsOn(engine, held)
        val anas = spawns
          .start(ana, Integrity.Member, asked("w-theirs", "Fix the typo.", None))
          .fold(e => throw new java.lang.AssertionError(e), identity)
        val none = new Origin.Work(held, ok(WorkName.of("w-none")))
        val stranger = TestAccounts.account("task:never-seen-sql-spawns")
        val told = Delegated.Unspawned(EdgeSpawns.NoRun)
        (
          spawns.status(bo, anas, Duration.Zero),
          spawns.status(ana, none, Duration.Zero),
          spawns.status(stranger, anas, Duration.Zero)
        ) ==> (told, told, told)
      } finally engine.close()
    }

    test("a status waiting on a running turn answers within a second of its end, with its ending") {
      val engine = LiveEngine.open(TestPostgres.freshDatabase("spawns_rung"), "test")
      val began = new CountDownLatch(1)
      val release = new CountDownLatch(1)
      try {
        // Rings as a turn does as it ends (Turn.ring), then ends with a reply.
        def body(id: WorkflowId)(using @unused d: Durable^): String = {
          began.countDown()
          release.await()
          val _ = engine.returned(turnOf(id), TurnEnding.Answered)
          s"${TurnEnding.Replied}: done"
        }
        engine.launch(body, noClose, noClose, noClose, noClose, LiveEngine.Unplaced, Vector.empty)
        val spawns = spawnsOn(engine, held)
        val origin = spawns
          .start(ana, Integrity.Member, asked("w-rung", "Fix the typo.", None))
          .fold(e => throw new java.lang.AssertionError(e), identity)
        val came = new AtomicReference[(Delegated, Long)]()
        val asking = new Thread(() => {
          val d = spawns.status(ana, origin, 1.minute)
          came.set((d, System.nanoTime()))
        })
        asking.start()
        // Running, not queued, and waited on: its status is asleep in the watch.
        val until = System.nanoTime() + 30.seconds.toNanos
        val _ = began.await(30, java.util.concurrent.TimeUnit.SECONDS)
        while (engine.watching.waiting == 0 && System.nanoTime() < until) Thread.sleep(20)
        val ended = System.nanoTime()
        release.countDown()
        asking.join(2.minutes.toMillis)
        val (stood, at) = came.get()
        (
          stood match {
            case Delegated.Failed(child, _) => endedAs.get(child)
            case other => other.toString
          },
          (at - ended).nanos < 1.second
        ) ==> (TurnEnding.word(TurnEnding.Answered), true)
      } finally {
        release.countDown()
        engine.close()
      }
    }

    test("a status whose turn ends unrung hears it at its next reread, from the workflow's end") {
      val config = TestPostgres.freshDatabase("spawns_reread")
      val engine = LiveEngine.open(config, "test")
      val began = new CountDownLatch(1)
      val release = new CountDownLatch(1)
      val watch =
        new SqlWatch(config, engine.dataSource, engine.opener, EdgeWatch.Most, reread = 2.seconds)
      try {
        def body(@unused id: WorkflowId)(using @unused d: Durable^): String = {
          began.countDown()
          release.await()
          s"${TurnEnding.Replied}: done"
        }
        engine.launch(body, noClose, noClose, noClose, noClose, LiveEngine.Unplaced, Vector.empty)
        val spawns = new SqlSpawns(
          engine.sqlInbox,
          watch,
          engine.dataSource,
          engine.opener,
          engine.clock,
          coders(held),
          Set(held),
          engine.conversations,
          engine.requests,
          ending
        )
        val origin = spawns
          .start(ana, Integrity.Member, asked("w-reread", "Fix the typo.", None))
          .fold(e => throw new java.lang.AssertionError(e), identity)
        val came = new AtomicReference[(Delegated, Long)]()
        val asking = new Thread(() => {
          val d = spawns.status(ana, origin, 1.minute)
          came.set((d, System.nanoTime()))
        })
        asking.start()
        val until = System.nanoTime() + 30.seconds.toNanos
        val _ = began.await(30, java.util.concurrent.TimeUnit.SECONDS)
        while (watch.waiting == 0 && System.nanoTime() < until) Thread.sleep(20)
        val ended = System.nanoTime()
        release.countDown()
        asking.join(2.minutes.toMillis)
        val (stood, at) = came.get()
        (
          stood match {
            case Delegated.Failed(child, _) => endedAs.get(child)
            case other => other.toString
          },
          (at - ended).nanos < 3.seconds
        ) ==> (TurnEnding.word(TurnEnding.Answered), true)
      } finally {
        release.countDown()
        watch.close()
        engine.close()
      }
    }

    test("a status gives its run's branch only to a reader cleared for the run's room") {
      val config = TestPostgres.freshDatabase("spawns_withheld")
      val engine = LiveEngine.open(config, "test")
      try {
        // Each turn ends with its branch call answered, as a coding run's does.
        def body(id: WorkflowId)(using @unused d: Durable^): String = {
          val turn = turnOf(id)
          val slot = BranchRequest.slot(turn)
          val request = ToolRequest(
            slot,
            ToolRequest.Protocol,
            turn.conversationId,
            held.place,
            PrincipalId.Local,
            BranchRequest.Tool,
            Permit.Free,
            Retry.Rerun,
            BranchRequest.arguments(None),
            Set.empty,
            None,
            grit.dbos.sql.TestTx.atPublic
          )
          val answer = ujson.write(
            OutcomeJson.answer(
              BranchRequest.answer(
                BranchState(ok(WorkName.of("w-any")), grit.core.place.BranchPrefix.Grit, None, None)
              )
            )
          )
          // Dispatched, then answered as an edge answers it ([[SqlDesk.answer]]), committed.
          LiveDb.transaction(config) { (tx: Tx^) ?=>
            new SqlToolRequests().dispatch(Vector(request)).map { _ =>
              Using.resource(
                Tx.connection(tx)
                  .prepareStatement(
                    "UPDATE grit.tool_requests SET state = 'answered', outcome = ?::jsonb, " +
                      "answered_at = clock_timestamp() WHERE key = ?"
                  )
              ) { s =>
                s.setString(1, answer)
                s.setString(2, slot.key)
                s.executeUpdate()
              }
            }
          } ==> Right(1)
          val _ = engine.returned(turn, TurnEnding.Answered)
          s"${TurnEnding.Replied}: done"
        }
        engine.launch(body, noClose, noClose, noClose, noClose, LiveEngine.Unplaced, Vector.empty)
        // What an ended run comes to here: its branch, as the reader's transaction read it.
        def branched(
            child: TurnRef,
            @unused cap: grit.core.message.SpendCap,
            @unused ended: TurnEnding,
            @unused reply: grit.core.inbox.SpawnReply,
            spent: grit.core.message.Cost,
            branch: Option[BranchState]
        ): Delegated = Delegated.Limited(child, None, spent, branch)
        val spawns = engine.spawns(coders(held), Set(held), branched)
        // Ana, cleared for public rooms alone: one run's room is public, the other's internal.
        def stood(name: String, label: Label) = {
          val _ = LiveDb.conversation(config, Origin.Work(held, ok(WorkName.of(name))), label)
          val origin = spawns
            .start(ana, Integrity.Member, asked(name, "Fix the typo.", None))
            .fold(e => throw new java.lang.AssertionError(e), identity)
          spawns.status(ana, origin, 1.minute) match {
            case Delegated.Limited(_, _, _, branch) => branch
            case other => throw new java.lang.AssertionError(other.toString)
          }
        }
        (stood("w-public", Label.Public), stood("w-internal", Label.at(Level.Internal))) ==>
          (
            Some(
              BranchState(ok(WorkName.of("w-any")), grit.core.place.BranchPrefix.Grit, None, None)
            ),
            None
          )
      } finally engine.close()
    }
    test(
      "findings to a caller's run start its next turn, and delegate_status then reports that turn"
    ) {
      val engine = LiveEngine.open(TestPostgres.freshDatabase("spawns_reviewed"), "test")
      try {
        def body(@unused id: WorkflowId)(using @unused d: Durable^): String =
          s"${TurnEnding.Replied}: done"
        engine.launch(body, noClose, noClose, noClose, noClose, LiveEngine.Unplaced, Vector.empty)
        val spawns = spawnsOn(engine, held)
        val origin = spawns
          .start(ana, Integrity.Member, asked("w-reviewed", "Fix the typo.", None))
          .fold(e => throw new java.lang.AssertionError(e), identity)
        // Its first turn runs and ends; its end is what a review reads.
        def endedRun(): Option[TurnRef] =
          engine.sqlInbox
            .run(origin, ana)
            .toOption
            .flatten
            .flatMap((turn, _) => engine.sqlInbox.ended(turn).toOption.flatten.map(_ => turn))
        val until = System.nanoTime() + 60.seconds.toNanos
        while (endedRun().isEmpty && System.nanoTime() < until) Thread.sleep(50)
        val first = endedRun().fold(sys.error("the run's first turn never ended"))(identity)
        val findings = WentOn.Findings
          .of("Add a test.")
          .fold(e => throw new java.lang.AssertionError(e), identity)
        val next = spawns.sentBack(ana, Integrity.Member, origin, findings)
        val began = next match {
          case Right(NextTurn.Started(turn)) => Some(turn.turnSeq)
          case _ => None
        }
        val reported = spawns.status(ana, origin, 10.seconds) match {
          case Delegated.Waiting(child, _) => Some(child)
          case Delegated.Failed(child, _) => Some(child)
          case _ => None
        }
        (first.turnSeq, began, reported.map(_.turnSeq)) ==> (
          TurnSeq.First,
          Some(TurnSeq(1)),
          Some(TurnSeq(1))
        )
      } finally engine.close()
    }

    test("findings to another account's run are refused as no run of theirs") {
      val engine = LiveEngine.open(TestPostgres.freshDatabase("spawns_theirs_reviewed"), "test")
      try {
        val spawns = spawnsOn(engine, held)
        val origin = spawns
          .start(ana, Integrity.Member, asked("w-not-anas", "Fix the typo.", None))
          .fold(e => throw new java.lang.AssertionError(e), identity)
        val findings = WentOn.Findings
          .of("Add a test.")
          .fold(e => throw new java.lang.AssertionError(e), identity)
        val theirs = spawns.sentBack(bo, Integrity.Member, origin, findings)
        val noRun = spawns.sentBack(
          bo,
          Integrity.Member,
          Origin.Work(held, ok(WorkName.of("w-never-begun"))),
          findings
        )
        (theirs, noRun) ==> (Left(InboxError.NotAsker(bo)), Left(InboxError.NotAsker(bo)))
      } finally engine.close()
    }
  }
}
