package grit.turn

import grit.core.agent.{SubagentFixtures, Subagents}
import grit.core.document.InMemoryDocuments
import grit.core.durable.{InMemoryDurable, StepRecord}
import grit.core.edge.InMemoryEdges
import grit.core.files.InMemoryPieces
import grit.core.id.ToolCallId
import grit.core.inbox.TurnEnding
import grit.core.message.{AssistantBlock, Message, StopReason, Tokens, Usage}
import grit.core.model.TurnProfile
import grit.core.place.Place
import grit.core.prompt.Fenced
import grit.core.store.{
  InMemoryConversationStore,
  InMemoryEntryStore,
  InMemoryModelProfileStore,
  InMemoryPrincipals,
  InMemoryUsageLedger,
  Origin,
  Payload
}
import grit.core.tool.Outcome
import grit.core.visibility.{Clearance, Integrity, Label, Level}

import utest.*

/** A spawned child's turn: it runs as its type says, never with its parent's settings. */
object TurnSpawnTests extends TestSuite {
  import TurnFixtures.*

  private val repository: Place = SubagentFixtures.scratch.place
  private val room: Place = Origin.Slack("T1", "C1", "1.0").place

  /** A run of work in [[SubagentFixtures.scratch]]. */
  private val work: Origin =
    Origin.Work(SubagentFixtures.scratch, SubagentFixtures.ok(grit.core.place.WorkName.of("w1")))

  /** The tools grit may add to a child's turn. */
  private val every = Set("read_hidden", "extract", "task_status")

  private def calling(text: String, calls: (String, String)*): Message.Assistant =
    Message.Assistant(
      Vector(AssistantBlock.Text(text)).filter(_ => text.nonEmpty) ++ calls.map((id, name) =>
        AssistantBlock.ToolCall(ToolCallId(id), name, ujson.Obj("path" -> "a.txt"))
      ),
      if (calls.isEmpty) StopReason.EndTurn else StopReason.ToolUse,
      Usage(Tokens(10), Tokens(2), Tokens.Zero, Some(BigDecimal("0.001"))),
      "m"
    )

  /** A conversation of `from` and the in-memory inbox over its stores, which keeps each ring; when
    * `from` is a spawned child's, its parent is started, so a ring reaches it.
    */
  private final class Ringing(from: Origin) {
    val entries = new InMemoryEntryStore
    val conversations = new grit.core.store.InMemoryConversationStore
    val inbox: grit.core.inbox.InMemoryInbox^ = new grit.core.inbox.InMemoryInbox(
      conversations,
      entries,
      new grit.core.store.InMemoryPrincipals,
      new InMemoryUsageLedger,
      grit.core.spend.Budget(java.time.ZoneOffset.UTC, None),
      grit.core.visibility.Visibility.Shipped,
      grit.core.identity.TestAccounts.principal,
      new grit.core.visibility.InMemoryRecorded(),
      new grit.core.edge.InMemoryEdges
    )
    val parent: grit.core.id.TurnRef =
      from match {
        case Origin.Spawned(p, _, _) => p
        case _ =>
          grit.core.id.TurnRef(grit.core.id.ConversationId("none"), grit.core.id.TurnSeq.First)
      }
    inbox.started = Vector(parent)

    // Written and read only on the test's own thread, through the rings the turn makes.
    @caps.unsafe.untrackedCaptures
    var rang = 0

    /** The inbox, each ring it is asked for counted in [[rang]], kept or not. */
    private val counted: grit.core.inbox.SpawnInbox^ =
      new grit.core.inbox.ForwardingSpawnInbox(inbox) {
        override def returned(child: grit.core.id.TurnRef, ending: TurnEnding) = {
          rang += 1
          inbox.returned(child, ending)
        }
      }

    /** The edge serving the repository, answering each request at once. */
    val served: Served = edgeAt(new InMemoryDurable, repository)

    /** The turn's body over these stores, offered `subagents`, its model `provider`. */
    def body(subagents: Spawnable, provider: Scripted)(id: grit.core.id.WorkflowId)(using
        grit.core.durable.Durable^
    ): String =
      spawnedBody(
        entries,
        provider,
        served,
        new Files(Map.empty),
        subagents,
        from,
        conversations = conversations,
        spawns = counted
      )(id)
  }

  /** A reply calling `calls`, priced at `usd`. */
  private def costing(usd: String, calls: (String, String)*): Message.Assistant =
    calling("", calls*)
      .copy(usage = Usage(Tokens(10), Tokens(2), Tokens.Zero, Some(BigDecimal(usd))))

  /** Routing whose spend is read from `ledger`, asking no task. */
  private def spendingFrom(ledger: InMemoryUsageLedger) =
    routing(
      new Tasks(Left(grit.core.triage.Weighing.Unweighed.Unavailable)),
      spending = ledger
    )

  /** Whether `q` is grit's own call for its run's branch as a turn ends. */
  private def branched(q: grit.core.edge.ToolRequest): Boolean =
    q.tool == grit.core.edge.BranchRequest.Tool

  /** A model that calls `first` on its first call and answers "done" after. */
  private def model(first: (String, String)*): Scripted =
    new Scripted((_, n) => Right(if (n == 0) calling("", first*) else calling("done")))

  /** The edge at `at`, advertising [[hostedTools]] there, answering each request at once. */
  private def edgeAt(durable: InMemoryDurable, at: Place): Served = {
    val edge = new Served(new InMemoryEdges, durable, _ => Serve.Now(Outcome.Done("read")), at)
    edge.advertise(hostedTools)
    edge
  }

  /** The stub classifier's answers, each call priced. */
  /** The coding type of [[coders]], its coding tools `prod` alone, which asks a person first. */
  private val prodders: Spawnable = Spawnable.of(
    Subagents
      .of(
        Vector(
          SubagentFixtures.ok(
            SubagentFixtures
              .subagent(SubagentFixtures.coder, SubagentFixtures.coding, Integrity.WritesOut)
          )
        )
      )
      .fold(why => throw new java.lang.AssertionError(why), identity),
    (_, _) => Vector(hostedProd),
    Set.empty
  )

  private val gatedCoders: Spawnable = TurnFixtures.gatedCoders(SubagentFixtures.coding)

  private final class PricedClassifier extends grit.core.classify.Classifier {
    protected def answer(
        state: ujson.Value,
        questions: Vector[grit.core.classify.Question]
    ): Either[grit.core.classify.ClassifierError, grit.core.classify.Answers] =
      Right(
        grit.models.StubClassifier
          .answers(state, questions)
          .copy(usage = Usage(Tokens(20), Tokens(1), Tokens.Zero, Some(BigDecimal("0.00001"))))
      )
  }

  /** A type of [[scholars]] whose turns make at most 8 calls, above the deployment's 5. */
  private val eightCalls: Spawnable = scholarsLimited(
    grit.core.agent.Subagent.CallLimit
      .of(8)
      .fold(why => throw new java.lang.AssertionError(why), identity)
  )

  /** Routing that allots every root the fewest calls: each is answered a chat. */
  private def chatRouted(): TurnRouting^ = routing(
    new Tasks(
      Right(
        HardInvestigation.copy(features =
          grit.core.allot.Features
            .of(
              Map(grit.core.allot.TaskKind.Chat -> grit.core.period.Probability.clamped(0.9)),
              grit.core.period.Probability.clamped(0.1)
            )
            .getOrElse(throw new java.lang.AssertionError())
        )
      )
    )
  )

  /** How many requests a turn of `turn` made whose model calls a tool on every call. */
  private def requestsOf(
      entries: InMemoryEntryStore,
      turn: grit.core.id.TurnRef,
      subagents: Spawnable,
      routed: TurnRouting^,
      catalog: grit.core.model.Catalog = TestCatalog
  ): Int = {
    val durable = new InMemoryDurable
    val provider = new Scripted((_, _) => Right(calling("", "c" -> "lookup")))
    val _ = durable.run(turn.workflowId)(
      spawnedBody(
        entries,
        provider,
        edgeAt(durable, room),
        new Files(Map.empty),
        subagents,
        work,
        catalog = catalog,
        routing = routed
      )
    )
    provider.requests.size
  }

  private def offered(provider: Scripted): Set[String] =
    provider.requests.headOption.toVector.flatMap(_.tools.map(_.name)).toSet

  /** What the first request of a coding child of `subagents`, at its repository, offers. */
  private def offeredChild(subagents: Spawnable): Set[String] = {
    val entries = new InMemoryEntryStore
    val turn = spawn(entries, SubagentFixtures.coder, "Fix the typo.")
    val durable = new InMemoryDurable
    val provider = model()
    durable.run(turn.workflowId)(
      spawnedBody(
        entries,
        provider,
        edgeAt(durable, repository),
        new Files(Map.empty),
        subagents,
        spawnedFrom(repository)
      )
    )
    offered(provider)
  }

  val tests = Tests {
    test(
      "a coding child of a run of work is offered its type's coding tools, run by the edge at its repository, and none of its parent's"
    ) {
      val entries = new InMemoryEntryStore
      val turn = spawn(entries, SubagentFixtures.coder, "Fix the typo.")
      val durable = new InMemoryDurable
      val edge = edgeAt(durable, repository)
      val ws = new Files(Map("a.txt" -> "alpha"))
      val provider = model(("t1", "fetch"))
      durable.run(turn.workflowId)(
        spawnedBody(entries, provider, edge, ws, coders, spawnedFrom(repository))
      )
      (offered(provider) -- every, edge.sent.filterNot(branched).map(_.workspace), ws.reads) ==>
        (Set("fetch"), Vector(repository), 0)
    }

    test(
      "a coding child's turn sends grit's call for its branch as it ends, answered, failed or over its cap, with its note's check, and waits for its answer"
    ) {
      val check = SubagentFixtures.ok(grit.core.host.Argv.of("git", "status"))
      val state = grit.core.agent.BranchState(
        SubagentFixtures.ok(grit.core.place.WorkName.of("s1-0-0123456789abcdef")),
        grit.core.place.BranchPrefix.Grit,
        None,
        Some(grit.core.store.Acceptance.Passed)
      )

      /** What a coding child's turn, its model `provider`, sent for its branch, and which of its
        * steps it took for it.
        */
      def ended(
          provider: Scripted
      ): (String, Vector[grit.core.edge.ToolRequest], Vector[String]) = {
        val entries = new InMemoryEntryStore
        val turn = spawn(entries, SubagentFixtures.coder, "Fix the typo.", check = Some(check))
        val durable = new InMemoryDurable
        val ledger = new InMemoryUsageLedger
        val edge = new Served(
          new InMemoryEdges,
          durable,
          q =>
            if (branched(q)) Serve.Now(grit.core.edge.BranchRequest.answer(state))
            else Serve.Now(Outcome.Done("read")),
          repository
        )
        edge.advertise(hostedTools)
        val ran = durable.run(turn.workflowId)(
          spawnedBody(
            entries,
            provider,
            edge,
            new Files(Map.empty),
            coders,
            spawnedFrom(repository),
            ledger = ledger,
            routing = spendingFrom(ledger)
          )
        )
        (
          TurnEnding.word(TurnEnding.of(ran)),
          edge.sent.filter(branched),
          durable.recordedSteps(turn.workflowId).filter(_.startsWith("branch:"))
        )
      }
      val answering = new Scripted((_, _) => Right(calling("done")))
      val failing =
        new Scripted((_, _) => Left(grit.core.provider.ProviderError.Refused("refused")))
      val spending = new Scripted((_, _) => Right(costing("0.03", "c" -> "fetch")))
      val asked = Vector(ended(answering), ended(failing), ended(spending))
      (
        asked.map(_._1),
        asked.map(_._2.map(q => (q.slot.round, q.tool, q.arguments))),
        asked.map(_._3)
      ) ==> (
        Vector("answered", "failed:model", "failed:over-cap"),
        Vector.fill(3)(
          Vector(
            (
              grit.core.id.CallSlot.Ending,
              grit.core.edge.BranchRequest.Tool,
              grit.core.edge.BranchRequest.arguments(Some(check))
            )
          )
        ),
        Vector.fill(3)(Vector("branch:send"))
      )
    }

    test(
      "a turn not rooted on a spawn note sends no branch call and takes no step for one; a child that codes nowhere sends none"
    ) {
      val ordinary = new Ringing(work)
      val said = say(ordinary.entries, "Fix the typo.")
      val ordinaryRun = new InMemoryDurable
      val _ = ordinaryRun.run(said.workflowId)(
        ordinary.body(coders, new Scripted((_, _) => Right(calling("done"))))
      )
      val scholarly = new Ringing(spawnedFrom(room))
      val asked = spawn(scholarly.entries, SubagentFixtures.scholar, "Find the release date.")
      val scholarRun = new InMemoryDurable
      val _ = scholarRun.run(asked.workflowId)(
        scholarly.body(scholars, new Scripted((_, _) => Right(calling("done"))))
      )
      (
        ordinaryRun.recordedSteps(said.workflowId).filter(_.contains("branch")),
        scholarRun.recordedSteps(asked.workflowId).filter(_.contains("branch")),
        scholarly.served.sent.filter(branched) ++ ordinary.served.sent.filter(branched)
      ) ==> (
        Vector.empty,
        Vector("DBOS.patch-branch-state", "branch:send"),
        Vector.empty
      )
    }

    test(
      "a coding child's turn recorded before its branch was read replays on the old path, sending no branch call"
    ) {
      val entries = new InMemoryEntryStore
      val turn = spawn(entries, SubagentFixtures.coder, "Fix the typo.")
      def body(edge: Served)(id: grit.core.id.WorkflowId)(using grit.core.durable.Durable^) =
        spawnedBody(
          entries,
          new Scripted((_, _) => Right(calling("done"))),
          edge,
          new Files(Map.empty),
          coders,
          spawnedFrom(repository)
        )(id)
      val before = new InMemoryDurable(unpatched = Set(TurnBranch.Patch))
      val first = edgeAt(before, repository)
      val ran = before.run(turn.workflowId)(body(first))
      val again = new InMemoryDurable()
      val second = edgeAt(again, repository)
      val replayed = again.replay(turn.workflowId, before.history(turn.workflowId))(body(second))
      (
        replayed,
        before.recordedSteps(turn.workflowId).filter(_.contains("branch")),
        (first.sent ++ second.sent).filter(branched)
      ) ==> (Right(ran), Vector.empty, Vector.empty)
    }

    test(
      "a coding child of a Slack thread is offered no coding tools: nothing serves its repository"
    ) {
      val entries = new InMemoryEntryStore
      val turn = spawn(entries, SubagentFixtures.coder, "Fix the typo.")
      val durable = new InMemoryDurable
      val edge = edgeAt(durable, room)
      val provider = model()
      durable.run(turn.workflowId)(
        spawnedBody(entries, provider, edge, new Files(Map.empty), coders, spawnedFrom(room))
      )
      (offered(provider) -- every, edge.sent) ==> (Set.empty[String], Vector.empty)
    }

    test(
      "a coding child whose type declares no outside rule is offered task_status and none of topic, read_hidden and extract: its one message is never asked about, and nothing hidden from it can be read"
    ) {
      offeredChild(gatedCoders).intersect(
        Set("topic", "task_status", "read_hidden", "extract", "fetch")
      ) ==>
        Set("task_status", "fetch")
    }

    test(
      "a coding child whose type declares an outside rule is offered task_status and extract and none of topic and read_hidden: what is hidden from it can be asked a question, never read"
    ) {
      offeredChild(TurnFixtures.gatedCoders(SubagentFixtures.codingOutside)).intersect(
        Set("topic", "task_status", "read_hidden", "extract", "fetch")
      ) ==>
        Set("task_status", "extract", "fetch")
    }

    test(
      "a coding child whose type declares an outside rule has its extract call answered and its read_hidden call bound to no tool"
    ) {
      val entries = new InMemoryEntryStore
      val turn = spawn(entries, SubagentFixtures.coder, "Fix the typo.")
      val durable = new InMemoryDurable
      val asking: Message.Assistant = Message.Assistant(
        Vector(
          AssistantBlock.ToolCall(ToolCallId("t1"), "read_hidden", ujson.Obj("name" -> "h1")),
          AssistantBlock.ToolCall(
            ToolCallId("t2"),
            "extract",
            ujson.Obj("name" -> "h1", "question" -> "Is it late?", "shape" -> "yes_no")
          )
        ),
        StopReason.ToolUse,
        Usage(Tokens(10), Tokens(2), Tokens.Zero, Some(BigDecimal("0.001"))),
        "m"
      )
      val provider =
        new Scripted((_, n) => Right(if (n == 0) asking else calling("done")))
      durable.run(turn.workflowId)(
        spawnedBody(
          entries,
          provider,
          edgeAt(durable, repository),
          new Files(Map.empty),
          TurnFixtures.gatedCoders(SubagentFixtures.codingOutside),
          spawnedFrom(repository)
        )
      )
      def resultOf(id: String): Option[String] =
        provider.requests
          .lift(1)
          .flatMap(_.messages.collectFirst {
            case Message.ToolResult(call, content, _) if ToolCallId.value(call) == id =>
              grit.core.context.Unfenced(content)
          })
      (resultOf("t1").exists(_.contains("Nothing in the request")), resultOf("t2")) ==>
        (false, Some("Nothing in the request you answered is hidden as h1."))
    }

    test("a child's task_status is worded for a handoff going back to its parent, on every call") {
      val entries = new InMemoryEntryStore
      val turn = spawn(entries, SubagentFixtures.coder, "Fix the typo.")
      val durable = new InMemoryDurable
      val provider = model(("t1", "fetch"))
      durable.run(turn.workflowId)(
        spawnedBody(
          entries,
          provider,
          edgeAt(durable, repository),
          new Files(Map("a.txt" -> "alpha")),
          coders,
          spawnedFrom(repository)
        )
      )
      // The words are pinned in TurnLoopTests; this pins that a child's turn is sent them, its
      // summary asked on its own prefix among the calls.
      val child = TaskStatus.schema(false, TaskStatus.Handoff.ToParent).description
      provider.requests.map(_.tools.find(_.name == "task_status").map(_.description)) ==>
        Vector.fill(3)(Some(child))
    }

    test(
      "a child's requests rebuild from its record as sent, and its window record keeps the started line"
    ) {
      val entries = new InMemoryEntryStore
      val turn = spawn(entries, SubagentFixtures.coder, "Fix the typo.")
      val durable = new InMemoryDurable
      val provider = model(("t1", "fetch"))
      val conversations = new InMemoryConversationStore
      val profiles = profilesKept()
      durable.run(turn.workflowId)(
        spawnedBody(
          entries,
          provider,
          edgeAt(durable, repository),
          new Files(Map("a.txt" -> "alpha")),
          coders,
          spawnedFrom(repository),
          conversations = conversations,
          profiles = profiles
        )
      )
      val steps = durable
        .history(turn.workflowId)
        .map(s =>
          StepRecord(
            s.name,
            s.outcome match {
              case InMemoryDurable.Outcome.Output(value) => Some(value)
              case InMemoryDurable.Outcome.Threw(_) | InMemoryDurable.Outcome.Marker => None
            },
            None
          )
        )
      val reads = TurnRecord.Reads(
        conversations,
        entries,
        new InMemoryPrincipals,
        new InMemoryDocuments,
        new InMemoryPieces,
        Prompts,
        ToolSets,
        profiles
      )
      given grit.core.store.Tx = grit.dbos.sql.TestTx.fake
      val dated = entries.get(Turn.windowId(turn)).toOption.flatten.map(_.payload).collect {
        case w: Payload.Window => w.carry.map(_.dated)
      }
      (
        TurnRecord
          .requests(turn, steps, reads)
          .map(c => c.looped.map(_.request) ++ c.answered.map(_.on).toVector ++ c.summary.toVector),
        dated
      ) ==> (
        Right(provider.requests),
        Some(
          Some(
            Some(
              "This run was started Thu 1970-01-01 00:00 UTC. Times grit shows you in your view " +
                "are UTC. Write each time in your reply with its zone."
            )
          )
        )
      )
    }

    test("a child's first message dates when its run was started, speaking of no person") {
      val entries = new InMemoryEntryStore
      val turn = spawn(entries, SubagentFixtures.coder, "Fix the typo in README.md.")
      val durable = new InMemoryDurable
      val provider = model()
      durable.run(turn.workflowId)(
        spawnedBody(
          entries,
          provider,
          edgeAt(durable, repository),
          new Files(Map.empty),
          coders,
          spawnedFrom(repository)
        )
      )
      provider.requests.headOption.flatMap(_.messages.headOption) ==> Some(
        Message.User(
          "This run was started Thu 1970-01-01 00:00 UTC. Times grit shows you in your view " +
            "are UTC. Write each time in your reply with its zone."
        )
      )
    }

    test(
      "a child's first request opens with its task under grit's note, and its prompt says whose task it is and what it is called"
    ) {
      val entries = new InMemoryEntryStore
      val turn = spawn(entries, SubagentFixtures.coder, "Fix the typo in README.md.")
      val durable = new InMemoryDurable
      val provider = model()
      durable.run(turn.workflowId)(
        spawnedBody(
          entries,
          provider,
          edgeAt(durable, repository),
          new Files(Map.empty),
          coders,
          spawnedFrom(repository)
        )
      )
      val first = provider.requests.headOption
      // After the note every turn's first message is dated by.
      val task = first.flatMap(_.messages.drop(1).headOption)
      (
        task,
        first.map(
          _.system.linesIterator
            .filter(l => l.startsWith("This run does") || l.startsWith("In this run"))
            .toVector
        )
      ) ==> (
        Some(
          Message.User(
            "<grit_note>\nAnother conversation started this run to do one task. The task, as " +
              "that conversation wrote it, follows this note.\n</grit_note>\n" +
              "Fix the typo in README.md."
          )
        ),
        Some(
          Vector(
            "This run does one task for another conversation. That task follows grit's note " +
              "at the start of your messages. Your last reply is passed back to that " +
              "conversation when the run ends, and nobody can answer a question here, so do " +
              "not ask one: finish the task, then say what you did and what you found.",
            "In this run you are called Coder."
          )
        )
      )
    }

    test(
      "every call a child makes is recorded at its price, its classifier's, its query's and its task's among them"
    ) {
      val entries = new InMemoryEntryStore
      val turn = spawn(entries, SubagentFixtures.scholar, "Find the release date.")
      val durable = new InMemoryDurable
      val ledger = new InMemoryUsageLedger
      val priced = new Scripted((_, _) => Right(calling("done")))
      durable.run(turn.workflowId)(
        spawnedBody(
          entries,
          priced,
          edgeAt(durable, room),
          new Files(Map.empty),
          scholars,
          spawnedFrom(room),
          ledger = ledger,
          summarizer = new Scripted((_, _) => Right(calling("a summary"))),
          classifier = new PricedClassifier,
          routing = routing(new Tasks(Right(HardInvestigation))),
          queries = true
        )
      )
      given grit.core.store.Tx = grit.dbos.sql.TestTx.fake
      val rows = ledger.of(turn.workflowId).fold(e => sys.error(e.toString), identity)
      (
        rows.map(r => grit.core.id.EntryId.value(r.entry) -> r.usage.costUsd),
        ledger.conversation(turn.conversationId).map(_.cost)
      ) ==> (
        // The task's ask as HardInvestigation prices it, the classifier's as PricedClassifier
        // does, and every model call as `calling`.
        Vector(
          "route:c1:0" -> Some(BigDecimal("0.0000252")),
          "move:c1:0:needs" -> Some(BigDecimal("0.00001")),
          "move:c1:0:query" -> Some(BigDecimal("0.001")),
          "reply:c1:0" -> Some(BigDecimal("0.001")),
          "summary:c1:0" -> Some(BigDecimal("0.001"))
        ),
        Right(grit.core.message.Cost.Exact(BigDecimal("0.0030352")))
      )
    }

    test(
      "every round a child calls is made under its type's pin, not its deployment's turn pin, and its summary under its type's too"
    ) {
      val entries = new InMemoryEntryStore
      val turn = spawn(entries, SubagentFixtures.coder, "Fix the typo.")
      val durable = new InMemoryDurable
      val seen = new Pinnings
      durable.run(turn.workflowId)(
        spawnedBody(
          entries,
          // Two rounds, so a later round's pin is seen too.
          model("t1" -> "read_file"),
          edgeAt(durable, repository),
          new Files(Map.empty),
          coders,
          spawnedFrom(repository),
          seen = seen
        )
      )
      // Each round's call under its type's pin, and its summary under that pin too.
      val typed = SubagentFixtures.ladder.first.assignment.ref.toString
      seen.pins.map(_.assignment.ref.toString) ==> Vector(typed, typed, typed)
    }

    test("a spawned child's summary is asked on its own prefix, of its type's pin") {
      val entries = new InMemoryEntryStore
      val turn = spawn(entries, SubagentFixtures.coder, "Fix the typo.")
      val durable = new InMemoryDurable
      val provider = model("t1" -> "fetch")
      val summarizer = new Scripted((_, _) => Right(calling("the deployment's summary")))
      durable.run(turn.workflowId)(
        spawnedBody(
          entries,
          provider,
          edgeAt(durable, repository),
          new Files(Map.empty),
          coders,
          spawnedFrom(repository),
          summarizer = summarizer
        )
      )
      // The child's own model makes its last call, and is asked its summary as one more call on
      // that prefix: the deployment's summary model is asked nothing.
      val last = provider.requests.lift(1)
      val summary = provider.requests.lift(2)
      val tail = summary.zip(last).map((s, l) => s.messages.drop(l.messages.size))
      summarizer.requests.size ==> 0
      provider.requests.size ==> 3
      summary.zip(last).map((s, l) => s.messages.take(l.messages.size)) ==> last.map(_.messages)
      // After the last call's messages: its reply, then grit's note asking the summary, whole.
      tail ==> Some(
        Vector[Message](
          calling("done"),
          Message.User(Fenced.noted(Vector(TurnSummary.ItemUnnamed, TurnSummary.AgendaAsk)))
        )
      )
    }

    test(
      "a child's profile pins its type's ladder for the summary and the deployment's for the query"
    ) {
      val entries = new InMemoryEntryStore
      val turn = spawn(entries, SubagentFixtures.coder, "Fix the typo.")
      val durable = new InMemoryDurable
      val profiles = new InMemoryModelProfileStore
      durable.run(turn.workflowId)(
        spawnedBody(
          entries,
          model(),
          edgeAt(durable, repository),
          new Files(Map.empty),
          coders,
          spawnedFrom(repository),
          profiles = profiles
        )
      )
      given grit.core.store.Tx = grit.dbos.sql.TestTx.fake
      val own = TestCatalog.pinned(SubagentFixtures.ladder)
      val pinned = TurnProfile.of(own, own, TestCatalog.pin.query)
      profiles
        .of(turn.workflowId)
        .map(_.map(p => (p.id, p.turn, p.summary, p.query))) ==> Right(
        Some((pinned.id, own, own, TestCatalog.pin.query))
      )
    }

    test("a child's type's pin is pinned by the catalog in force as its turn starts") {
      val entries = new InMemoryEntryStore
      val turn = spawn(entries, SubagentFixtures.coder, "Fix the typo.")
      val durable = new InMemoryDurable
      val seen = new Pinnings
      durable.run(turn.workflowId)(
        spawnedBody(
          entries,
          model(),
          edgeAt(durable, repository),
          new Files(Map.empty),
          coders,
          spawnedFrom(repository),
          seen = seen
        )
      )
      seen.pins.headOption.map(_.version) ==> Some(TestCatalog.version)
    }

    test(
      "a child whose type's only pin is not cleared for its room makes no call and ends unfinished"
    ) {
      val entries = new InMemoryEntryStore
      val turn = spawn(entries, SubagentFixtures.coder, "Fix the typo.")
      val durable = new InMemoryDurable
      val provider = model()
      val internal = Label.at(Level.Internal)
      val ran = durable.run(turn.workflowId)(
        spawnedBody(
          entries,
          provider,
          edgeAt(durable, repository),
          new Files(Map.empty),
          coders,
          spawnedFrom(repository),
          db = grit.core.act.MovesFixtures.FakeDb(Clearance.of(internal), clearing(internal))
        )
      )
      (provider.requests.size, ran) ==> (
        0,
        "failed: uncleared: No model this deployment uses is cleared for this conversation's classification, [level: internal]. An administrator can clear one; until then I can't answer here."
      )
    }

    test(
      "a child whose spend reaches its cap mid-turn makes no further call and ends OverCap, at a spend its cap refuses"
    ) {
      val entries = new InMemoryEntryStore
      val turn = spawn(entries, SubagentFixtures.scholar, "Find the release date.")
      val durable = new InMemoryDurable
      val ledger = new InMemoryUsageLedger
      // Each call costs 0.03 against the type's cap of 0.05: the third round's gate refuses.
      val provider = new Scripted((_, _) => Right(costing("0.03", "c" -> "lookup")))
      val ran = durable.run(turn.workflowId)(
        spawnedBody(
          entries,
          provider,
          edgeAt(durable, room),
          new Files(Map.empty),
          scholars,
          spawnedFrom(room),
          ledger = ledger,
          routing = spendingFrom(ledger)
        )
      )
      given grit.core.store.Tx = grit.dbos.sql.TestTx.fake
      (
        ran,
        provider.requests.size,
        ledger.conversation(turn.conversationId).map(s => SubagentFixtures.spendCap.admits(s.cost))
      ) ==> ("failed: over-cap: its spend reached its cap of $0.05", 2, Right(false))
    }

    test(
      "a child that fails rings its parent with its ending, asking again on each rerun and kept once"
    ) {
      val w = new Ringing(spawnedFrom(repository))
      // Its type is not declared: it fails at its first step.
      val turn = spawn(w.entries, SubagentFixtures.coder, "Fix the typo.")
      def body(id: grit.core.id.WorkflowId)(using grit.core.durable.Durable^): String =
        w.body(Spawnable.empty, model())(id)
      val durable = new InMemoryDurable
      val ran = durable.run(turn.workflowId)(body)
      val rerun =
        new InMemoryDurable().replay(turn.workflowId, durable.history(turn.workflowId))(body)
      (ran, rerun, w.rang, w.inbox.returns) ==> (
        "failed: undeclared: no subagent of the type coder is declared",
        Right("failed: undeclared: no subagent of the type coder is declared"),
        2,
        Vector((w.parent, turn, TurnEnding.Failed(grit.core.act.FailureKind.Undeclared)))
      )
    }

    test("a child whose model's output ran out on thinking rings its parent Failed of that kind") {
      val child = new Ringing(spawnedFrom(room))
      val asked = spawn(child.entries, SubagentFixtures.scholar, "Find the release date.")
      val _ = new InMemoryDurable().run(asked.workflowId)(
        child.body(
          scholars,
          new Scripted((_, _) => Right(calling("").copy(stop = StopReason.MaxTokens)))
        )
      )
      child.inbox.returns ==> Vector(
        (child.parent, asked, TurnEnding.Failed(grit.core.act.FailureKind.OutOfOutput))
      )
    }

    test("a child that answers rings its parent Answered, and an ordinary turn rings no one") {
      val child = new Ringing(spawnedFrom(room))
      val asked = spawn(child.entries, SubagentFixtures.scholar, "Find the release date.")
      val answered = new InMemoryDurable().run(asked.workflowId)(
        child.body(scholars, new Scripted((_, _) => Right(calling("done"))))
      )
      val ordinary = new Ringing(Origin.Task("ring", "ordinary"))
      val said = say(ordinary.entries, "Hello.")
      val _ = new InMemoryDurable().run(said.workflowId)(
        ordinary.body(scholars, new Scripted((_, _) => Right(calling("hi"))))
      )
      (TurnEnding.of(answered), child.inbox.returns, ordinary.inbox.returns) ==> (
        TurnEnding.Answered,
        Vector((child.parent, asked, TurnEnding.Answered)),
        Vector.empty
      )
    }

    test(
      "a child whose spend cap cannot be read from its first turn makes no call, failing as the store's"
    ) {
      val entries = new InMemoryEntryStore
      // Its first turn shows it no Payload.Spawn, as a clearance below that note's would.
      val turn = say(entries, "Find the release date.")
      val durable = new InMemoryDurable
      val provider = model()
      val ran = durable.run(turn.workflowId)(
        spawnedBody(
          entries,
          provider,
          edgeAt(durable, room),
          new Files(Map.empty),
          scholars,
          spawnedFrom(room)
        )
      )
      (ran, provider.requests.size) ==>
        (s"failed: store: ${Rounding.CapUnread}", 0)
    }

    test("a child's later turn keeps to the spend cap its first turn's note set") {
      val entries = new InMemoryEntryStore
      val first = spawn(entries, SubagentFixtures.scholar, "Find the release date.")
      val ledger = new InMemoryUsageLedger
      locally {
        given grit.core.store.Tx = grit.dbos.sql.TestTx.fake
        ledger.called(
          "spent",
          first,
          Usage(Tokens(1), Tokens(1), Tokens.Zero, Some(BigDecimal("0.06")))
        )
      }
      val later = say(entries, "Go on.")
      val durable = new InMemoryDurable
      val provider = model()
      val ran = durable.run(later.workflowId)(
        spawnedBody(
          entries,
          provider,
          edgeAt(durable, room),
          new Files(Map.empty),
          scholars,
          spawnedFrom(room),
          ledger = ledger,
          routing = spendingFrom(ledger)
        )
      )
      (ran, provider.requests.size) ==>
        ("failed: over-cap: its spend reached its cap of $0.05", 0)
    }

    test(
      "a run of work begun by a spawn note whose spend reaches its cap mid-turn makes no further call and ends OverCap"
    ) {
      val entries = new InMemoryEntryStore
      val turn = spawn(entries, SubagentFixtures.scholar, "Find the release date.")
      val durable = new InMemoryDurable
      val ledger = new InMemoryUsageLedger
      // Each call costs 0.03 against the type's cap of 0.05: the third round's gate refuses.
      val provider = new Scripted((_, _) => Right(costing("0.03", "c" -> "lookup")))
      val ran = durable.run(turn.workflowId)(
        spawnedBody(
          entries,
          provider,
          edgeAt(durable, room),
          new Files(Map.empty),
          scholars,
          work,
          ledger = ledger,
          routing = spendingFrom(ledger)
        )
      )
      (ran, provider.requests.size) ==> ("failed: over-cap: its spend reached its cap of $0.05", 2)
    }

    test(
      "a run of work whose turn reads none of its conversation's entries makes no call, failing as the store's"
    ) {
      // Its entries are kept above the public clearance its turn reads at, so its note is hidden.
      val entries = new InMemoryEntryStore(c =>
        Some(
          grit.core.store.Conversation(
            c,
            work,
            grit.core.identity.Account.Local,
            java.time.Instant.EPOCH,
            Label.at(Level.Internal)
          )
        )
      )
      val turn = spawn(entries, SubagentFixtures.scholar, "Find the release date.")
      val durable = new InMemoryDurable
      val provider = model()
      val ran = durable.run(turn.workflowId)(
        spawnedBody(entries, provider, edgeAt(durable, room), new Files(Map.empty), scholars, work)
      )
      (ran, provider.requests.size) ==> (s"failed: store: ${Rounding.CapUnread}", 0)
    }

    test(
      "a later turn of a spawn-rooted run of work is pinned to its type's ladder and offered its type's tools"
    ) {
      val entries = new InMemoryEntryStore
      val first = spawn(entries, SubagentFixtures.coder, "Fix the typo.")
      val later = say(entries, "Go on.")
      val durable = new InMemoryDurable
      val provider = model("t1" -> "fetch")
      val seen = new Pinnings
      durable.run(later.workflowId)(
        spawnedBody(
          entries,
          provider,
          edgeAt(durable, repository),
          new Files(Map.empty),
          coders,
          work,
          seen = seen
        )
      )
      val typed = SubagentFixtures.ladder.first.assignment.ref.toString
      (
        later.turnSeq == first.turnSeq,
        seen.pins.headOption.map(_.assignment.ref.toString),
        offered(provider) -- every
      ) ==> (false, Some(typed), Set("fetch"))
    }

    test(
      "a run of work begun by a person's message is not capped, and is offered its deployment's tools"
    ) {
      val entries = new InMemoryEntryStore
      val turn = say(entries, "Fix the typo.")
      val ledger = new InMemoryUsageLedger
      locally {
        given grit.core.store.Tx = grit.dbos.sql.TestTx.fake
        ledger.called(
          "spent",
          turn,
          Usage(Tokens(1), Tokens(1), Tokens.Zero, Some(BigDecimal("1")))
        )
      }
      val durable = new InMemoryDurable
      val provider = model("t1" -> "fetch")
      val ran = durable.run(turn.workflowId)(
        spawnedBody(
          entries,
          provider,
          edgeAt(durable, repository),
          new Files(Map.empty),
          coders,
          work,
          ledger = ledger,
          routing = spendingFrom(ledger)
        )
      )
      (ran, provider.requests.size, offered(provider) -- every) ==>
        (
          "replied: reply:c1:0; summarised: summary:c1:0",
          2,
          Set("peek", "poke", "prod", "fetch", "topic")
        )
    }

    test(
      "a child's call of a tool that asks a person first is refused in its own step at once, asking no one and sending nothing"
    ) {
      val entries = new InMemoryEntryStore
      val turn = spawn(entries, SubagentFixtures.coder, "Fix the typo.")
      val durable = new InMemoryDurable
      val edge = edgeAt(durable, repository)
      val provider = model(("t1", "prod"))
      durable.run(turn.workflowId)(
        spawnedBody(
          entries,
          provider,
          edge,
          new Files(Map.empty),
          prodders,
          spawnedFrom(repository)
        )
      )
      given grit.core.store.Tx = grit.dbos.sql.TestTx.fake
      val results = entries.list(conversation).toOption.toVector.flatten.collect {
        case grit.core.store.Entry(_, _, _, _, _, Payload.Result(result, _), _, _) =>
          (result.content, result.isError)
      }
      val calls = durable.recordedSteps(turn.workflowId).filter(_.startsWith("call:0:0"))
      (offered(provider).contains("prod"), calls, results, edge.sent.filterNot(branched)) ==> (
        true,
        Vector("call:0:0"),
        Vector(
          (
            "prod asks a person first, and nobody waits on this call to approve it, so it did " +
              "not run.",
            true
          )
        ),
        Vector.empty
      )
    }

    test(
      "a child of a type its deployment does not declare ends at its first step, offered nothing and calling nothing"
    ) {
      val entries = new InMemoryEntryStore
      val turn = spawn(entries, SubagentFixtures.coder, "Fix the typo.")
      val durable = new InMemoryDurable
      val provider = model()
      val ran = durable.run(turn.workflowId)(
        spawnedBody(
          entries,
          provider,
          edgeAt(durable, repository),
          new Files(Map.empty),
          Spawnable.empty,
          spawnedFrom(repository)
        )
      )
      (
        ran,
        provider.requests.size,
        durable.history(turn.workflowId).map(_.name).contains(Turn.Step.Offer)
      ) ==> ("failed: undeclared: no subagent of the type coder is declared", 0, false)
    }

    test(
      "a child's call of delegate or of its parent's own tool runs neither, and neither runs once its type is gone mid-turn"
    ) {
      def offeredOfThem(provider: Scripted): Set[String] =
        provider.requests.flatMap(_.tools.map(_.name)).toSet.intersect(Set("delegate", "peek"))
      val entries = new InMemoryEntryStore
      val turn = spawn(entries, SubagentFixtures.coder, "Fix the typo.")
      val durable = new InMemoryDurable
      val ws = new Files(Map("a.txt" -> "alpha"))
      val first = model(("t1", "peek"), ("t2", "delegate"))
      // Its first call made, it crashes as its calls' results are kept; rerun under a
      // deployment that no longer declares its type.
      val crashing = new CrashOnInsert(
        entries,
        _.payload match {
          case _: grit.core.store.Payload.Result => true
          case _ => false
        }
      )
      try
        durable.run(turn.workflowId)(
          spawnedBody(
            crashing,
            first,
            edgeAt(durable, repository),
            ws,
            coders,
            spawnedFrom(repository)
          )
        )
      catch { case _: InMemoryDurable.Crash => "" }
      val again = model(("t3", "peek"), ("t4", "delegate"))
      durable.run(turn.workflowId)(
        spawnedBody(
          entries,
          again,
          edgeAt(durable, repository),
          ws,
          Spawnable.empty,
          spawnedFrom(repository)
        )
      )
      (offeredOfThem(first), offeredOfThem(again), ws.reads) ==> (
        Set.empty[String],
        Set.empty[String],
        0
      )
    }

    test(
      "a spawn-rooted run of work makes as many calls as its type allows, above its deployment's; routed the fewest, still its type's"
    ) {
      // The deployment's 5, or the type's 8, then the last call made once more as its reply calls a tool.
      val entries = new InMemoryEntryStore
      val turn = spawn(entries, SubagentFixtures.scholar, "Find the release date.")
      requestsOf(entries, turn, eightCalls, noRouting()) ==> 9
      val chat = new InMemoryEntryStore
      val asked = spawn(chat, SubagentFixtures.scholar, "Find the release date.")
      requestsOf(chat, asked, eightCalls, chatRouted()) ==> 9
    }

    test(
      "a turn rooted on no spawn keeps its deployment's calls whatever its types allow, and routed the fewest makes two"
    ) {
      val entries = new InMemoryEntryStore
      val turn = say(entries, "Find the release date.")
      requestsOf(entries, turn, eightCalls, noRouting()) ==> 6
      val chat = new InMemoryEntryStore
      val asked = say(chat, "Find the release date.")
      // Its deployment's pins are of two grades, so its root is asked its task.
      requestsOf(chat, asked, eightCalls, chatRouted(), GradedCatalog) ==> 3
    }
  }
}
