package grit.turn

import grit.core.act.MovesFixtures.FakeDb as LabelledDb
import grit.core.durable.{History, InMemoryDurable}
import grit.core.either.Got.got
import grit.core.id.{EntrySeq, TurnRef}
import grit.core.model.{Grade, ModelRef}
import grit.core.store.{InMemoryEntryStore, InMemoryUsageLedger, Payload}
import grit.core.visibility.Integrity
import grit.core.visibility.{Clearance, Label, Level, Recorded}

/** Writes this epoch's recorded turn histories, one per shape a turn can leave behind,
  * into `GRIT_HISTORIES/{Turn.Epoch}`. Never overwrites: a history, once written, is what
  * builds of this epoch must keep replaying. Run it when an epoch starts or a new shape
  * appears:
  *
  * {{{./mill grit.turn.test.runMain grit.turn.RecordTurnHistories}}}
  */
object RecordTurnHistories {
  import TurnFixtures.*

  def main(args: Array[String]): Unit = {
    val dir = os.Path(sys.env("GRIT_HISTORIES")) / Turn.Epoch
    os.makeDir.all(dir)
    for ((name, history) <- shapes) {
      val file = dir / s"$name.json"
      if (os.exists(file)) println(s"kept    $file")
      else {
        os.write(file, ujson.write(History.write(history), indent = 2) + "\n")
        println(s"wrote   $file")
      }
    }
  }

  private def recorded(durable: InMemoryDurable, turn: TurnRef): History = {
    val steps = durable.history(turn.workflowId)
    History("turn", turn.workflowId, Turn.Epoch, "recorded", steps, keptBy(steps))
  }

  /** `history` as it stood once its first `n` steps were recorded: a turn in flight. */
  private def inFlight(history: History, n: Int): History = {
    val steps = history.steps.take(n)
    history.copy(steps = steps, kept = keptBy(steps))
  }

  /** Each shape, by name. A name whose file was written before a later step existed keeps
    * that shorter history, so a new step that changes a shape gets a new name.
    */
  private def shapes: Vector[(String, History)] = {

    /** A turn said to grit under [[RoutedCatalog]], each read at `label` with `pairs` cleared
      * for it; heard instead when `heard`, under Within.
      */
    def routedTurn(label: Label, heard: Boolean, pairs: ModelRef*): History = {
      val w = speechWorld()
      val entries = if (heard) w.entries else new InMemoryEntryStore
      val turn = if (heard) w.turn else say(entries, "hello")
      val durable = new InMemoryDurable
      durable.run(turn.workflowId)(
        routedBody(
          entries,
          new RecordingProvider,
          new RecordingProvider,
          new QueryWriting(entries),
          LabelledDb(Clearance.of(label), clearing(label, pairs*)),
          RoutedCatalog,
          TurnSpeech(grit.core.speech.Speaking.Within(speechLimits), w.store, w.deliveries)
        )
      )
      recorded(durable, turn)
    }
    val internal = Label.at(Level.Internal)
    val routed = routedTurn(Label.Public, heard = false)

    /** A turn rooted on a heard message, its draft judged at 0.9, under `speaking`. */
    def heard(speaking: grit.core.speech.Speaking): History = {
      val w = speechWorld()
      val durable = new InMemoryDurable
      durable.run(w.turn.workflowId)(
        turnBodyWith(
          w.entries,
          new RecordingProvider,
          new Before(w.entries),
          w.ledger,
          new Judge(Some((0.9, 0.9))),
          TurnSpeech(speaking, w.store, w.deliveries)
        )
      )
      recorded(durable, w.turn)
    }

    /** A turn rooted on a heard message triage decided to answer as said to grit, under
      * Within; its model failing when `fail`.
      */
    def byName(fail: Boolean): History = {
      val w = speechWorld(answering = true)
      val durable = new InMemoryDurable
      durable.run(w.turn.workflowId)(
        turnBodyWith(
          w.entries,
          new RecordingProvider(fail = fail),
          new Before(w.entries),
          w.ledger,
          new AnswersYes(0.9),
          TurnSpeech(grit.core.speech.Speaking.Within(speechLimits), w.store, w.deliveries),
          weighing = TurnWeighing(
            directed(w),
            new Weighs(Left(grit.core.triage.Weighing.Unweighed.Unavailable))
          )
        )
      )
      recorded(durable, w.turn)
    }

    /** A turn rooted on a heard message whose offer fails, its conversation gone. */
    def heardFailedAtOffer: History = {
      val w = speechWorld()
      val edges = new grit.core.edge.InMemoryEdges
      val durable = new InMemoryDurable
      durable.run(w.turn.workflowId)(
        turnBodyWith(
          w.entries,
          new RecordingProvider,
          new Before(w.entries),
          w.ledger,
          new AnswersYes(0.9),
          TurnSpeech(grit.core.speech.Speaking.Within(speechLimits), w.store, w.deliveries),
          hosted = TurnHosting(
            new grit.core.store.InMemoryConversationStore,
            Prompts,
            ToolSets,
            edges,
            edges,
            new grit.core.store.InMemoryVoiceStore,
            LocalAsker
          )
        )
      )
      recorded(durable, w.turn)
    }

    val replied = {
      val entries = new InMemoryEntryStore
      val durable = new InMemoryDurable
      val turn = say(entries, "hello")
      durable.run(turn.workflowId)(turnBody(entries, new RecordingProvider))
      recorded(durable, turn)
    }
    val laterTurn = {
      val entries = new InMemoryEntryStore
      val durable = new InMemoryDurable
      durable.run(say(entries, "one").workflowId)(turnBody(entries, new RecordingProvider))
      val turn = say(entries, "two")
      durable.run(turn.workflowId)(turnBody(entries, new RecordingProvider))
      recorded(durable, turn)
    }
    // A second turn carrying the first's window: `carried` names its record.
    val carriedAppended = {
      val entries = new InMemoryEntryStore
      val durable = new InMemoryDurable
      durable.run(say(entries, "one").workflowId)(turnBody(entries, new RecordingProvider))
      val turn = say(entries, "two")
      durable.run(turn.workflowId)(turnBody(entries, new RecordingProvider))
      recorded(durable, turn)
    }
    // A second turn after one whose call failed, which kept no prefix: a boundary.
    val carriedBoundary = {
      val entries = new InMemoryEntryStore
      val durable = new InMemoryDurable
      durable.run(say(entries, "one").workflowId)(
        turnBody(entries, new RecordingProvider(fail = true))
      )
      val turn = say(entries, "two")
      durable.run(turn.workflowId)(turnBody(entries, new RecordingProvider))
      recorded(durable, turn)
    }
    val roomPlace = grit.core.place.Place.read("slack:T1/C1").fold(e => sys.error(e), identity)
    val room = grit.core.id.ConversationId("room")
    // What `in` said, a heard message a turn, from turn 0 on.
    def roomSaid(entries: InMemoryEntryStore, in: grit.core.id.ConversationId, texts: String*) =
      texts.zipWithIndex.foreach { (text, i) =>
        entries.insert(
          grit.core.store.Entry(
            grit.core.id.EntryId(s"${grit.core.id.ConversationId.value(in)}:$i"),
            in,
            grit.core.id.TurnSeq(i.toLong),
            None,
            EntrySeq(i.toLong),
            Payload.Heard(text),
            java.time.Instant.EPOCH,
            Integrity.Member
          )
        )(using grit.dbos.sql.TestTx.fake)
      }
    // Each window shows `sections`, appended to what is carried, when anything is.
    def roomDrawing(sections: grit.core.context.AssemblyRequest -> Vector[grit.core.store.Nearby]) =
      new Drawing {
        def window(request: grit.core.context.AssemblyRequest)(using
            grit.core.store.Db^
        ): Either[grit.core.context.AssemblyError, grit.core.context.Window] =
          Right(grit.core.context.Window(Vector.empty, Vector.empty, sections(request)))
        override def assemble(
            request: grit.core.context.AssemblyRequest,
            packing: grit.core.context.Packing
        )(using
            grit.core.store.Db^
        ): Either[grit.core.context.AssemblyError, grit.core.context.Projection] =
          window(request).map(w =>
            if (request.carried.parts.isEmpty) boundary(w)
            else grit.core.context.Projection.Appended(w, grit.core.message.Tokens.Zero)
          )
      }
    // A turn of a channel's top level whose search finds one of its room's closings.
    val roomClosingFound = {
      val entries = new InMemoryEntryStore
      val durable = new InMemoryDurable
      val turn = say(entries, "is the freeze on?")
      durable.run(turn.workflowId)(
        turnBodyWith(
          entries,
          new RecordingProvider,
          new Searching(
            entries,
            0,
            also = Vector(grit.core.context.Retrieved.Closing(room, EntrySeq(4)))
          ),
          new InMemoryUsageLedger,
          new Sifter,
          hosted = TurnFixtures.hosting(at = grit.core.store.Origin.Room("T1", "C1"))
        )
      )
      recorded(durable, turn)
    }
    // A thread's turn shown the room's turn it is under, then what the room said since.
    val roomThreadAsked = {
      val entries = new InMemoryEntryStore
      val durable = new InMemoryDurable
      roomSaid(entries, room, "is the freeze on?", "lunch?")
      val turn = say(entries, "until Friday?")
      val sections = Vector(
        grit.core.store.Nearby.Asked(room, roomPlace, Vector(EntrySeq(0))),
        grit.core.store.Nearby.Along(room, roomPlace, Vector(EntrySeq(1)))
      )
      durable.run(turn.workflowId)(
        turnBodyWith(
          entries,
          new RecordingProvider,
          roomDrawing(_ => sections),
          new InMemoryUsageLedger,
          hosted = TurnFixtures.hosting(at = grit.core.store.Origin.Thread("T1", "C1", "0.0"))
        )
      )
      recorded(durable, turn)
    }
    // A top level's carried turn, appending what a thread said since its last part.
    val roomCarriedAppended = {
      val entries = new InMemoryEntryStore
      val durable = new InMemoryDurable
      val thread = grit.core.id.ConversationId("thread")
      val threadPlace =
        grit.core.place.Place.read("slack:T1/C1/0.0").fold(e => sys.error(e), identity)
      roomSaid(entries, thread, "the freeze is Thursday", "the hall is booked")
      val drawing = roomDrawing(request =>
        Vector(
          grit.core.store.Nearby.Along(
            thread,
            threadPlace,
            Vector(EntrySeq(if (request.carried.parts.isEmpty) 0L else 1L))
          )
        )
      )
      val at = TurnFixtures.hosting(at = grit.core.store.Origin.Room("T1", "C1"))
      durable.run(say(entries, "one").workflowId)(
        turnBodyWith(entries, new RecordingProvider, drawing, new InMemoryUsageLedger, hosted = at)
      )
      val turn = say(entries, "two")
      durable.run(turn.workflowId)(
        turnBodyWith(entries, new RecordingProvider, drawing, new InMemoryUsageLedger, hosted = at)
      )
      recorded(durable, turn)
    }
    val modelFailed = {
      val entries = new InMemoryEntryStore
      val durable = new InMemoryDurable
      val turn = say(entries, "hello")
      durable.run(turn.workflowId)(turnBody(entries, new RecordingProvider(fail = true)))
      recorded(durable, turn)
    }
    val crashedBeforeAppend = {
      val store = new InMemoryEntryStore
      val durable = new InMemoryDurable
      val turn = say(store, "hello")
      try
        durable.run(turn.workflowId)(
          turnBody(new CrashOnInsert(store, isReply), new RecordingProvider)
        )
      catch { case _: InMemoryDurable.Crash => "" }
      recorded(durable, turn)
    }
    val summaryFailed = {
      val entries = new InMemoryEntryStore
      val durable = new InMemoryDurable
      val turn = say(entries, "hello")
      durable.run(turn.workflowId)(
        turnBody(entries, new RecordingProvider, summarizer = new RecordingProvider(fail = true))
      )
      recorded(durable, turn)
    }
    val crashedBeforeSummaryAppend = {
      val store = new InMemoryEntryStore
      val durable = new InMemoryDurable
      val turn = say(store, "hello")
      val entries = new CrashOnInsert(store, _.payload.isInstanceOf[Payload.Summary])
      try durable.run(turn.workflowId)(turnBody(entries, new RecordingProvider))
      catch { case _: InMemoryDurable.Crash => "" }
      recorded(durable, turn)
    }
    val queried = {
      val entries = new InMemoryEntryStore
      val durable = new InMemoryDurable
      val turn = say(entries, "hello")
      durable.run(turn.workflowId)(
        turnBodyWith(
          entries,
          new RecordingProvider,
          new Searching(entries, 25),
          new InMemoryUsageLedger,
          new Sifter
        )
      )
      recorded(durable, turn)
    }
    // A message said to grit that the needs gate rejects: its window drawn with no query.
    val unneeded = {
      val entries = new InMemoryEntryStore
      val durable = new InMemoryDurable
      val turn = say(entries, "thanks!")
      durable.run(turn.workflowId)(
        turnBodyWith(
          entries,
          new RecordingProvider,
          new Searching(entries, 5),
          new InMemoryUsageLedger,
          new Sifter(needs = 0.1)
        )
      )
      recorded(durable, turn)
    }
    // A heard message the needs gate rejects: kept nothing recalled, nothing drafted.
    val heardUnneeded = {
      val w = speechWorld()
      val durable = new InMemoryDurable
      durable.run(w.turn.workflowId)(
        turnBodyWith(
          w.entries,
          new RecordingProvider,
          new Searching(w.entries, 5),
          w.ledger,
          new Sifter(needs = 0.1),
          TurnSpeech(grit.core.speech.Speaking.Within(speechLimits), w.store, w.deliveries)
        )
      )
      recorded(durable, w.turn)
    }
    // A heard message whose search found candidates passing under GroundsAt alone: it takes the
    // patch `heard-quiet-exit` and keeps nothing recalled, nothing drafted.
    val heardQuiet = {
      val w = speechWorld()
      val durable = new InMemoryDurable
      durable.run(w.turn.workflowId)(
        turnBodyWith(
          w.entries,
          new RecordingProvider,
          new Searching(w.entries, 5),
          w.ledger,
          new Sifter(relevant = 0.6),
          TurnSpeech(grit.core.speech.Speaking.Within(speechLimits), w.store, w.deliveries)
        )
      )
      recorded(durable, w.turn)
    }
    val recalled = {
      val entries = new InMemoryEntryStore
      val durable = new InMemoryDurable
      val one = say(entries, "one")
      durable.run(one.workflowId)(turnBody(entries, new RecordingProvider))
      val turn = say(entries, "two")
      durable.run(turn.workflowId)(
        turnBodyWith(
          entries,
          new RecordingProvider,
          new Searching(entries, 1),
          new InMemoryUsageLedger
        )
      )
      recorded(durable, turn)
    }
    val nearby = {
      val entries = new InMemoryEntryStore
      val durable = new InMemoryDurable
      val api = grit.core.id.ConversationId("api")
      entries.insert(
        grit.core.store.Entry(
          grit.core.id.EntryId("api:u"),
          api,
          grit.core.id.TurnSeq(0),
          None,
          EntrySeq(0),
          Payload.Message(grit.core.message.Message.User("the invoice test is flaky")),
          java.time.Instant.EPOCH,
          Integrity.Member
        )
      )(using grit.dbos.sql.TestTx.fake)
      val turn = say(entries, "which fix did I settle on?")
      val place = grit.core.place.Place.read("fs:/home/nick/api").fold(e => sys.error(e), identity)
      val section = grit.core.store.Nearby.Open(api, place, Vector(EntrySeq(0)))
      val near = new Drawing {
        def window(request: grit.core.context.AssemblyRequest)(using
            grit.core.store.Db^
        ): Either[grit.core.context.AssemblyError, grit.core.context.Window] =
          Right(
            grit.core.context.Window(Vector.empty, Vector(TurnFixtures.queried), Vector(section))
          )
      }
      durable.run(turn.workflowId)(
        turnBodyWith(entries, new RecordingProvider, near, new InMemoryUsageLedger)
      )
      recorded(durable, turn)
    }
    // A window holding a plugin's document, and one collected before the model call: the
    // assemble step records both versions, and record-window counts them placed.
    val documented = {
      val entries = new InMemoryEntryStore
      val durable = new InMemoryDurable
      val documents = new grit.core.document.InMemoryDocuments
      val digest = got(grit.core.id.PluginName.of("digest"))
      val terms = got(
        grit.core.document.DocumentTerms.of(
          got(grit.core.document.DocLabel.of("Weekly digest")),
          grit.core.document.DocWeight.Unscaled,
          scala.concurrent.duration.Duration(30, "days"),
          10
        )
      )
      given grit.core.store.Tx = grit.dbos.sql.TestTx.fake
      documents.declare(Vector(digest -> terms))
      val board = got(grit.core.place.Place.read("slack:T1/C1"))
      def write(key: String, text: String): grit.core.id.DocumentVersionId =
        documents
          .keeper(digest, terms)
          .write(
            got(grit.core.id.DocKey.of(key)),
            grit.core.visibility.Label.Public,
            Integrity.Member,
            board,
            got(grit.core.document.DocText.of(text)),
            ujson.Obj(),
            None,
            java.time.Instant.EPOCH
          ) match {
          case Right(grit.core.document.Written.Versioned(v, _, _)) => v
          case other => sys.error(s"not written: $other")
        }
      val week = write("week", "Deploys frozen until Friday.")
      val gone = write("old", "Deploys open.")
      val _ = documents.forget(gone)
      val turn = say(entries, "when does the freeze end?")
      val held = new Drawing {
        def window(request: grit.core.context.AssemblyRequest)(using
            grit.core.store.Db^
        ): Either[grit.core.context.AssemblyError, grit.core.context.Window] =
          Right(
            grit.core.context.Window(Vector.empty, Vector.empty, Vector.empty, Vector(week, gone))
          )
      }
      durable.run(turn.workflowId)(
        turnBodyWith(
          entries,
          new RecordingProvider,
          held,
          new InMemoryUsageLedger,
          documents = documents
        )
      )
      recorded(durable, turn)
    }
    // Another conversation's record, and one whose closing was collected before the model
    // call: its section is dropped from the request, and the window keeps naming it.
    val nearbyClosed = {
      val entries = new InMemoryEntryStore
      val durable = new InMemoryDurable
      val ops = grit.core.id.ConversationId("ops")
      entries.insert(
        grit.core.store.Entry(
          grit.core.id.EntryId("ops:closing"),
          ops,
          grit.core.id.TurnSeq(3),
          None,
          EntrySeq(4),
          Payload.Closed(
            grit.core.id.PeriodSeq.First,
            grit.core.period.CloseReason.Lapsed,
            grit.core.period.TestClosings.prose("Froze deploys until Friday.")
          ),
          java.time.Instant.EPOCH,
          Integrity.Member
        )
      )(using grit.dbos.sql.TestTx.fake)
      val turn = say(entries, "when does the freeze end?")
      val thread = (ts: String) =>
        grit.core.place.Place.read(s"slack:T1/C1/$ts").fold(e => sys.error(e), identity)
      val sections = Vector(
        grit.core.store.Nearby.Closed(ops, thread("2.0"), EntrySeq(4)),
        grit.core.store.Nearby.Closed(
          grit.core.id.ConversationId("old"),
          thread("1.0"),
          EntrySeq(0)
        )
      )
      val near = new Drawing {
        def window(request: grit.core.context.AssemblyRequest)(using
            grit.core.store.Db^
        ): Either[grit.core.context.AssemblyError, grit.core.context.Window] =
          Right(grit.core.context.Window(Vector.empty, Vector(TurnFixtures.queried), sections))
      }
      durable.run(turn.workflowId)(
        turnBodyWith(entries, new RecordingProvider, near, new InMemoryUsageLedger)
      )
      recorded(durable, turn)
    }
    val crashedRecordingWindow = {
      val store = new InMemoryEntryStore
      val durable = new InMemoryDurable
      val turn = say(store, "hello")
      val entries = new CrashOnInsert(store, _.payload.isInstanceOf[Payload.Window])
      try durable.run(turn.workflowId)(turnBody(entries, new RecordingProvider))
      catch { case _: InMemoryDurable.Crash => "" }
      recorded(durable, turn)
    }

    /** `said` answered in turn in one conversation, with the stub classifier (failing when
      * `down`), the last turn's entries crashing where `crash` says; the last turn's history.
      */
    def onAgenda(
        said: Vector[String],
        down: Boolean = false,
        crash: Option[grit.core.store.Entry -> Boolean] = None
    ): History = answered(said, new RecordingProvider, down, crash)

    /** As [[onAgenda]], the last turn answered by `provider`. */
    def answered(
        said: Vector[String],
        provider: grit.core.provider.Provider^,
        down: Boolean = false,
        crash: Option[grit.core.store.Entry -> Boolean] = None,
        summary: String = ""
    ): History = {
      val store = new InMemoryEntryStore
      val durable = new InMemoryDurable
      val classifier = new CountingClassifier(fail = down)
      said.dropRight(1).foreach { text =>
        val t = say(store, text)
        durable.run(t.workflowId)(turnBody(store, new RecordingProvider, classifier = classifier))
      }
      val turn = say(store, said.lastOption.getOrElse("hello"))
      val entries = crash.fold[grit.core.store.EntryStore](store)(new CrashOnInsert(store, _))
      val summarizer = new Scripted((r, _) =>
        if (summary.isEmpty) new grit.models.StubProvider().complete(r)
        else
          Right(
            grit.core.message.Message.Assistant(
              Vector(grit.core.message.AssistantBlock.Text(summary)),
              grit.core.message.StopReason.EndTurn,
              grit.core.message.Usage(
                grit.core.message.Tokens.Zero,
                grit.core.message.Tokens.Zero,
                grit.core.message.Tokens.Zero,
                None
              ),
              "s"
            )
          )
      )
      try
        durable.run(turn.workflowId)(
          turnBody(entries, provider, summarizer = summarizer, classifier = classifier)
        )
      catch { case _: InMemoryDurable.Crash => "" }
      recorded(durable, turn)
    }

    /** `said` answered in turn in one conversation with the stub classifier, the last turn by
      * `provider` with `peek` and `poke` offered over a checkout of `a.txt`, `b.txt` and
      * `c.txt`, its entries crashing where `crash` says and `answers` (call id, approval)
      * sent once it reaches its first ask; the last turn's history.
      */
    def looping(
        said: Vector[String],
        provider: grit.core.provider.Provider^,
        crash: Option[grit.core.store.Entry -> Boolean] = None,
        answers: Vector[(String, grit.core.approval.Approval)] = Vector.empty,
        gated: Boolean = false,
        extracted: Option[ujson.Value] = None,
        limit: Option[grit.core.message.Tokens] = None,
        recipe: grit.core.recipe.TurnRecipe = grit.core.recipe.TurnRecipe.Shipped
    ): History = {
      // The summary's pair answers an extraction with `extracted`, and is the stub otherwise.
      val summarizer: grit.core.provider.Provider^ = extracted match {
        case Some(answer) => answering(answer)
        case None => new grit.models.StubProvider()
      }
      val store = new InMemoryEntryStore
      val durable = new InMemoryDurable
      val classifier = new CountingClassifier
      said.dropRight(1).foreach { text =>
        val t = say(store, text)
        durable.run(t.workflowId)(turnBody(store, new RecordingProvider, classifier = classifier))
      }
      val turn = say(store, said.lastOption.getOrElse("hello"))
      val ws = new Files(Map("a.txt" -> "alpha", "b.txt" -> "beta", "c.txt" -> "gamma"))
      def run(entries: grit.core.store.EntryStore): String =
        try
          durable.run(turn.workflowId)(
            tooledBody(
              entries,
              provider,
              new InMemoryUsageLedger,
              summarizer,
              classifier,
              ws,
              if (gated) gatedTools(ws) else tools(ws),
              limit.fold(5)(_ => 12),
              limit = limit,
              recipe = recipe
            )
          )
        catch { case _: InMemoryDurable.Crash => "" }
      if (answers.nonEmpty) {
        // A send needs the turn started: stop it at its ask, which records nothing, and
        // answer there.
        run(crashingAtAsk(store))
        answers.foreach { (call, approval) =>
          val topic = grit.core.approval.Approval.topic(grit.core.id.ToolCallId(call))
          durable.send(turn.workflowId, topic, grit.core.approval.Approval.encode(approval))
        }
      }
      run(crash.fold[grit.core.store.EntryStore](store)(new CrashOnInsert(store, _)))
      recorded(durable, turn)
    }

    /** One turn whose model calls `first` in its first reply and answers after, its hosted
      * calls sent to an edge that treats each as `serve` says (unadvertised when `advertised`
      * is false), `answers` (call id, approval) sent once it reaches its first ask, its
      * entries crashing where `crash` says.
      */
    def hosting(
        first: Vector[(String, String, ujson.Value)],
        serve: grit.core.edge.ToolRequest -> Serve,
        advertised: Boolean = true,
        answers: Vector[(String, grit.core.approval.Approval)] = Vector.empty,
        crash: Option[grit.core.store.Entry -> Boolean] = None
    ): History = {
      val store = new InMemoryEntryStore
      val durable = new InMemoryDurable
      val turn = say(store, "hosted")
      val edge = new Served(new grit.core.edge.InMemoryEdges, durable, serve)
      if (advertised) edge.advertise(hostedTools)
      val provider =
        new Scripted((_, n) => Right(if (n == 0) calling("", first*) else calling("done")))
      def run(entries: grit.core.store.EntryStore): String =
        try durable.run(turn.workflowId)(hostedBody(entries, provider, edge))
        catch { case _: InMemoryDurable.Crash => "" }
      if (answers.nonEmpty) {
        run(crashingAtAsk(store))
        answers.foreach { (call, approval) =>
          val topic = grit.core.approval.Approval.topic(grit.core.id.ToolCallId(call))
          durable.send(turn.workflowId, topic, grit.core.approval.Approval.encode(approval))
        }
      }
      run(crash.fold[grit.core.store.EntryStore](store)(new CrashOnInsert(store, _)))
      recorded(durable, turn)
    }

    def calling(
        text: String,
        calls: (String, String, ujson.Value)*
    ): grit.core.message.Message.Assistant =
      grit.core.message.Message.Assistant(
        Vector(grit.core.message.AssistantBlock.Text(text)).filter(_ => text.nonEmpty) ++
          calls.map((id, name, args) =>
            grit.core.message.AssistantBlock
              .ToolCall(grit.core.id.ToolCallId(id), name, args)
          ),
        grit.core.message.StopReason.ToolUse,
        grit.core.message.Usage(
          grit.core.message.Tokens(10),
          grit.core.message.Tokens(2),
          grit.core.message.Tokens.Zero,
          Some(BigDecimal("0.001"))
        ),
        "m"
      )

    /** A turn rooted on a heard message, under Within, that reads a reached service
      * ([[heardReachingBody]]): its call answered there, at the undeclared service's
      * integrity, untrusted, so its draft, judged at 0.9, is held, not posted.
      */
    def heardReaching: History = {
      val w = speechWorld()
      val durable = new InMemoryDurable
      durable.run(w.turn.workflowId)(
        heardReachingBody(
          w,
          durable,
          _ => Serve.Now(grit.core.tool.Outcome.Done("The freeze moved to Thursday.")),
          new Judge(Some((0.9, 0.9))),
          grit.core.speech.Speaking.Within(speechLimits)
        )
      )
      recorded(durable, w.turn)
    }

    def peeking(p: String): ujson.Value = ujson.Obj("path" -> p)

    /** `peek` a, then `peek` b and c, then the answer. */
    def threeRounds = new TurnFixtures.Scripted((r, n) =>
      n match {
        case 0 => Right(calling("looking", ("t1", "peek", peeking("a.txt"))))
        case 1 =>
          Right(calling("", ("t2", "peek", peeking("b.txt")), ("t3", "peek", peeking("c.txt"))))
        case _ => new grit.models.StubProvider().complete(r.copy(tools = Vector.empty))
      }
    )

    /** `peek` a, then task_status alone, declaring done; then the answer in text. */
    def doneEarly = new TurnFixtures.Scripted((_, n) =>
      Right(
        n match {
          case 0 => calling("moving", ("t0", "peek", peeking("a.txt")))
          case 1 =>
            calling(
              "",
              ("status", "task_status", ujson.Obj("state" -> "done", "handoff" -> "Moved a."))
            )
          case _ => calling("Moved a.")
        }
      )
    )

    Vector(
      "loop-three-rounds" -> looping(Vector("read them"), threeRounds),
      // Every reply calls peek, its last's too: recorded before the patch last-call-refused,
      // the last reply's call was dropped and its text answered.
      "loop-last-called" -> looping(
        Vector("read them"),
        new TurnFixtures.Scripted((_, n) =>
          Right(calling(s"read $n", (s"t$n", "peek", peeking("a.txt"))))
        )
      ),
      // Under the patch last-call-refused: the last reply's call is refused, and the call made
      // again answers in text.
      "loop-last-refused" -> looping(
        Vector("read them"),
        new TurnFixtures.Scripted((_, n) =>
          Right(
            if (n < 5) calling(s"read $n", (s"t$n", "peek", peeking("a.txt")))
            else calling("all read")
          )
        )
      ),
      // A turn briefed for one task, cut at its limit: task_status offered on every call, and
      // its reply to the last call with tools declares the task done.
      "loop-cut-declared" -> looping(
        Vector("move them"),
        new TurnFixtures.Scripted((_, n) =>
          Right(
            (if (n < 3) calling(s"moving $n", (s"t$n", "peek", peeking("a.txt")))
             else
               calling(
                 "",
                 (
                   "status",
                   "task_status",
                   ujson.Obj("state" -> "done", "handoff" -> "All moved.")
                 )
               ))
              .copy(usage =
                grit.core.message.Usage(
                  grit.core.message.Tokens(1000L + 600L * n),
                  grit.core.message.Tokens(2),
                  grit.core.message.Tokens.Zero,
                  None
                )
              )
          )
        ),
        limit = Some(grit.core.message.Tokens(2500)),
        recipe = grit.core.recipe.TurnRecipe.Tasked
      ),
      // A turn briefed for one task whose calls ran out, no limit cutting it: recorded before
      // a budget's own last calls ended its turn at its limit, its task_status alone on the last
      // call with tools was refused as early, and its last call answered in text.
      "loop-tasked-calls-ran-out" -> looping(
        Vector("move them"),
        new TurnFixtures.Scripted((_, n) =>
          Right(
            if (n < 3) calling(s"moving $n", (s"t$n", "peek", peeking("a.txt")))
            else if (n == 3)
              calling(
                "",
                (
                  "status",
                  "task_status",
                  ujson.Obj("state" -> "more", "handoff" -> "Moved three; d.txt is left.")
                )
              )
            else calling("Moved three; d.txt is left.")
          )
        ),
        recipe = grit.core.recipe.TurnRecipe.Tasked
      ),
      // The same turn once a budget's own last calls end its turn at its limit: its
      // task_status alone on its last call with tools ends it, its handoff the answer.
      "loop-tasked-calls-ended" -> looping(
        Vector("move them"),
        new TurnFixtures.Scripted((_, n) =>
          Right(
            if (n < 3) calling(s"moving $n", (s"t$n", "peek", peeking("a.txt")))
            else
              calling(
                "",
                (
                  "status",
                  "task_status",
                  ujson.Obj("state" -> "more", "handoff" -> "Moved three; d.txt is left.")
                )
              )
          )
        ),
        recipe = grit.core.recipe.TurnRecipe.Tasked
      ),
      // A turn briefed for one task that calls task_status alone, declaring done, before it is
      // ending: recorded before the patch task-status-done-early, that call was refused as
      // early, and the next call answered in text.
      "loop-tasked-done-early-refused" -> looping(
        Vector("move them"),
        doneEarly,
        recipe = grit.core.recipe.TurnRecipe.Tasked
      ),
      // The same turn under the patch task-status-done-early: its task_status ends it, its
      // handoff the answer.
      "loop-tasked-done-early" -> looping(
        Vector("move them"),
        doneEarly,
        recipe = grit.core.recipe.TurnRecipe.Tasked
      ),
      // A result believed at nothing withholds post, which requires member, from the next
      // round, and the call of it there is answered that it is withheld.
      "gated-withheld" -> looping(Vector("read and post"), gatedScript, gated = true),
      // peek's result is hidden as h1, since reading it would withdraw post; read through
      // read_hidden, it is shown and withholds post, whose call is then answered withheld.
      "gated-hidden" -> looping(Vector("read and post"), hidingScript, gated = true),
      // peek's result is hidden as h1 and asked a yes-or-no question through extract, whose
      // answer is believed at the turn's level: post stays offered, and its call runs.
      "gated-extracted" -> looping(
        Vector("read and post"),
        extractingScript,
        gated = true,
        extracted = Some(ujson.Bool(true))
      ),
      "loop-approved" -> looping(
        Vector("poke a"),
        new TurnFixtures.Scripted((r, n) =>
          if (n == 0) Right(calling("", ("t1", "poke", peeking("a.txt"))))
          else new grit.models.StubProvider().complete(r.copy(tools = Vector.empty))
        ),
        answers = Vector("t1" -> grit.core.approval.Approval.Approved)
      ),
      "loop-crashed-in-tool" -> looping(
        Vector("read them"),
        threeRounds,
        crash = Some(e => grit.core.id.EntryId.value(e.id).startsWith("result:"))
      ),
      "loop-verdict" -> looping(
        Vector("hello", "knots? ~0.1", "back ~0.5"),
        new TurnFixtures.Scripted((r, n) =>
          if (n == 0)
            Right(
              calling(
                "",
                ("v", "topic", ujson.Obj("about" -> "earlier", "earlier" -> "new topic (2)")),
                ("t1", "peek", peeking("a.txt"))
              )
            )
          else new grit.models.StubProvider().complete(r.copy(tools = Vector.empty))
        )
      ),
      "topical-first" -> onAgenda(Vector("hello")),
      "topical-same" -> onAgenda(Vector("hello", "more ~0.9")),
      "topical-uncertain" -> onAgenda(Vector("hello", "hm ~0.5")),
      "topical-changed-new" -> onAgenda(Vector("hello", "knots? ~0.1")),
      "topical-changed-back" ->
        onAgenda(Vector("hello", "knots? ~0.1", "back ~0.1 ~back:new topic (2)")),
      "topical-unclassified" -> onAgenda(Vector("hello", "more"), down = true),
      "topical-crashed-placing" ->
        onAgenda(Vector("hello", "more"), crash = Some(_.payload.isInstanceOf[Payload.Agenda])),
      "topical-verdict" -> onAgenda(
        Vector(
          "hello",
          "knots? ~0.1",
          """back ~0.5 #call:{"about":"earlier","name":"new topic (2)"}"""
        )
      ),
      "topical-verdict-no-call" -> answered(
        Vector("hello", "hm ~0.5"),
        new Scripted((r, _) =>
          new grit.models.StubProvider().complete(r.copy(tools = Vector.empty))
        )
      ),
      "topical-verdict-plain" -> answered(
        Vector("hello", "hm ~0.5"),
        new Scripted((r, n) =>
          if (n == 0) new grit.models.StubProvider().complete(r)
          else if (r.tools.isEmpty) new grit.models.StubProvider().complete(r)
          else Left(grit.core.provider.ProviderError.Unavailable("HTTP 529"))
        )
      ),
      "topical-verdict-crashed-between-rounds" -> answered(
        Vector("hello", "hm ~0.5"),
        new Scripted((r, n) =>
          if (n == 1) throw new InMemoryDurable.Crash
          else new grit.models.StubProvider().complete(r)
        )
      ),
      "topical-described" -> answered(
        Vector("knots?"),
        new RecordingProvider,
        summary = "Summary: Asked about knots.\nTopic: Knots\nAbout: which knot holds."
      ),
      "crashed-recording-window" -> crashedRecordingWindow,
      "nearby" -> nearby,
      "nearby-closed" -> nearbyClosed,
      "documented" -> documented,
      "recalled" -> recalled,
      "queried" -> queried,
      "unneeded" -> unneeded,
      "heard-unneeded" -> heardUnneeded,
      "heard-quiet" -> heardQuiet,
      "summary-failed" -> summaryFailed,
      "crashed-before-summary-append" -> crashedBeforeSummaryAppend,
      "heard-posted" -> heard(grit.core.speech.Speaking.Within(speechLimits)),
      "heard-shadowed" -> heard(grit.core.speech.Speaking.Shadow(speechLimits)),
      // A job's occasion, live: drafted from its document unsearched, judged, posted at its room.
      "occasion" -> {
        val w = occasionWorld()
        val durable = new InMemoryDurable
        durable.run(w.turn.workflowId)(
          turnBodyWith(
            w.speech.entries,
            new RecordingProvider,
            new Before(w.speech.entries),
            w.speech.ledger,
            new Judge(Some((0.9, 0.9))),
            TurnSpeech(
              grit.core.speech.Speaking.Within(
                speechLimits.copy(occasions =
                  Some(grit.core.speech.Occasions(grit.core.speech.Occasions.Suggested))
                )
              ),
              w.speech.store,
              w.speech.deliveries
            ),
            documents = w.documents
          )
        )
        recorded(durable, w.turn)
      },
      // A heard turn offered a reached service's read tool, calling it, its draft held as
      // believed below outside.
      "heard-reached-read" -> heardReaching,
      // A heard message triage answered as said to grit: an addressed turn's steps, and, its
      // model failing, its failure kept in record-speech.
      "by-name-replied" -> byName(fail = false),
      "by-name-failed" -> byName(fail = true),
      // A heard turn whose offer failed: its failure kept in record-failure.
      "heard-failed-at-offer" -> heardFailedAtOffer,
      "replied" -> replied,
      "stitched-first-in-order" -> {
        // Its placement waited for, a workflow of its own.
        val ch = new StitchChannel(
          Payload.Message(grit.core.message.Message.User("@grit is this a real question?"))
        )
        val (durable, _) = ch.run(new FirstOption)
        recorded(durable, ch.turn)
      },
      // A heard turn whose workspace's only source triage answered below the recipe's
      // threshold: weighed, and its workspace's tools withheld.
      "heard-withheld" -> {
        val t = new Sourced.Thread(heard = true, Some(Sourced.repoReads(0.1)))
        t.run()
        recorded(t.durable, t.turn)
      },
      // A message said to grit, its workspace's service offered by its source: asked, the
      // call's cost in the ledger with the offer, and the tools withheld.
      "addressed-weighed" -> {
        val t = new Sourced.Thread(
          heard = false,
          None,
          addressed = grit.core.recipe.Offering.BySource(grit.core.period.Probability.clamped(0.2))
        )
        t.run()
        recorded(t.durable, t.turn)
      },
      // The same, its weighing failed: why kept by kind, everything offered.
      "addressed-failed" -> {
        val t = new Sourced.Thread(
          heard = false,
          None,
          addressed = grit.core.recipe.Offering.BySource(grit.core.period.Probability.clamped(0.2)),
          asked = Left(grit.core.triage.Weighing.Unweighed.PlacementLate)
        )
        t.run()
        recorded(t.durable, t.turn)
      },
      "later-turn" -> laterTurn,
      "carried-appended" -> carriedAppended,
      "carried-boundary" -> carriedBoundary,
      // The same two under the carry-reasons patch: `carried` records the record it carries,
      // or why it drew afresh (no prefix).
      "carried-reasoned-appended" -> carriedAppended,
      "carried-reasoned-boundary" -> carriedBoundary,
      // A channel's top level and a thread under it (ADR 0060).
      "room-closing-found" -> roomClosingFound,
      "room-thread-asked" -> roomThreadAsked,
      "room-carried-appended" -> roomCarriedAppended,
      "model-failed" -> modelFailed,
      "crashed-before-append" -> crashedBeforeAppend,
      "hosted-read" -> hosting(
        Vector(("h1", "fetch", ujson.Obj("path" -> "a.txt"))),
        _ => Serve.Now(grit.core.tool.Outcome.Done("alpha"))
      ),
      "hosted-round" -> hosting(
        Vector("a.txt", "b.txt", "c.txt").zipWithIndex.map((p, i) =>
          (s"h$i", "fetch", ujson.Obj("path" -> p))
        ),
        q => Serve.Now(grit.core.tool.Outcome.Done(q.arguments("path").str))
      ),
      "hosted-approved" -> hosting(
        Vector(("h1", "prod", ujson.Obj("path" -> "a.txt"))),
        _ => Serve.Now(grit.core.tool.Outcome.Done("prodded")),
        answers = Vector("h1" -> grit.core.approval.Approval.Approved)
      ),
      "hosted-unserved" -> hosting(
        Vector(("h1", "fetch", ujson.Obj("path" -> "a.txt"))),
        _ => Serve.Never,
        advertised = false
      ),
      "hosted-expired" -> hosting(
        Vector(("h1", "fetch", ujson.Obj("path" -> "a.txt"))),
        _ => Serve.Never
      ),
      "hosted-slow" -> hosting(
        Vector(("h1", "fetch", ujson.Obj("path" -> "a.txt"))),
        _ => Serve.Later(grit.core.tool.Outcome.Done("late alpha"))
      ),
      "hosted-orphaned" -> hosting(
        Vector(("h1", "fetch", ujson.Obj("path" -> "a.txt"))),
        _ => Serve.Claimed
      ),
      // Rung, its `DBOS.recv` recorded, and crashed keeping the answer in `tool:0:0`.
      "hosted-rung-crashed-before-tool" -> hosting(
        Vector(("h1", "fetch", ujson.Obj("path" -> "a.txt"))),
        _ => Serve.Now(grit.core.tool.Outcome.Done("alpha")),
        crash = Some(_.payload.isInstanceOf[Payload.Result])
      ),
      "routed" -> routed,
      "routed-second-rung" ->
        routedTurn(internal, heard = false, RoutedFlash, RoutedSummary, RoutedQuery),
      "routed-no-summary" -> routedTurn(internal, heard = false, RoutedFlash, RoutedQuery),
      "routed-no-query" -> routedTurn(internal, heard = false, RoutedFlash, RoutedSummary),
      "uncleared-said" -> routedTurn(internal, heard = false),
      "uncleared-heard" -> routedTurn(internal, heard = true),
      "routed-crashed-after-route" ->
        inFlight(routed, routed.steps.indexWhere(_.name == Turn.Step.Route) + 1),
      "routed-tasked" -> {
        // Its turn pins span two grades, so its root is asked: hard, so strong at high
        // effort, with twice the calls; the call's cost kept by offer.
        val entries = new InMemoryEntryStore
        val turn = say(entries, "why did signups drop in March?")
        val durable = new InMemoryDurable
        durable.run(turn.workflowId)(
          routedBody(
            entries,
            new RecordingProvider,
            new RecordingProvider,
            new QueryWriting(entries),
            LabelledDb(
              Clearance.of(internal),
              clearing(internal, RoutedFlash, RoutedSummary, RoutedQuery)
            ),
            GradedCatalog,
            routing = routing(new Tasks(Right(HardInvestigation)))
          )
        )
        recorded(durable, turn)
      },
      "routed-floored" -> {
        // Its turn pins span two grades and its root's ask comes too late, so it would take
        // its first pin; its room's strong baseline raises it to the strong one.
        val entries = new InMemoryEntryStore
        val turn = say(entries, "what's the standup link?")
        val room = grit.core.visibility.TestLabels.place("slack:T1/C-ops")
        val durable = new InMemoryDurable
        durable.run(turn.workflowId)(
          routedBody(
            entries,
            new RecordingProvider,
            new RecordingProvider,
            new QueryWriting(entries),
            LabelledDb(
              Clearance.inRoom(room, internal, internal),
              clearing(internal, RoutedFlash, RoutedSummary, RoutedQuery),
              Recorded(
                Map(room -> Recorded.Kept(None, None, quiet = false, Some(Grade.Strong))),
                Map.empty
              )
            ),
            GradedCatalog,
            routing = routing(new Tasks(Left(grit.core.triage.Weighing.Unweighed.Late)))
          )
        )
        recorded(durable, turn)
      },
      // A spawned child's first turn, recorded before a turn took its type's settings: its
      // offer names no root, so it reads as addressed.
      "spawned-untyped" -> {
        val entries = new InMemoryEntryStore
        val turn = spawn(entries, grit.core.agent.SubagentFixtures.coder, "Fix the typo.")
        val durable = new InMemoryDurable
        val ws = new Files(Map.empty)
        durable.run(turn.workflowId)(
          tooledBody(
            entries,
            new RecordingProvider,
            new InMemoryUsageLedger,
            new grit.models.StubProvider(),
            NoClassifier,
            ws,
            tools(ws),
            5,
            hosted = hostedTools
          )
        )
        recorded(durable, turn)
      },
      // A parent whose delegate call's child replied, its read recorded before a child's
      // branch was read with it.
      "delegated-replied" -> {
        import TurnDelegateTests.{asked, delegating, said}
        val durable = new InMemoryDurable
        val world = new TurnDelegateTests.Parenting(
          durable,
          new Scripted((_, _) => Right(said("Found it.")))
        )
        val _ = world.run(delegating(asked))
        recorded(durable, world.parent)
      },
      // A later turn of that parent whose delegate call sent findings back to its run, which
      // replied in its next turn.
      "reviewed-continued" -> {
        import TurnDelegateTests.{answering, asked, delegating, reviewing}
        val durable = new InMemoryDurable
        val world = new TurnDelegateTests.Parenting(durable, answering("Found it.", "Fixed it."))
        val _ = world.run(delegating(asked))
        val run = world.named(world.parent)
        recorded(durable, world.turn(delegating(reviewing(run, "Cite the year.")), "p2"))
      }
    )
  }
}
