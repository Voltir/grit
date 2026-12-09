package grit.job.replay

import grit.core.durable.{History, InMemoryDurable}
import grit.core.id.{SourceId, WorkflowId}
import grit.core.identity.Account
import grit.core.message.Message
import grit.core.store.Origin
import grit.core.visibility.{Label, Level}
import grit.job.run.Run
import grit.job.run.RunFixtures.*
import grit.turn.Turn

/** Writes this epoch's recorded run histories, one per shape a run can leave behind, into
  * `GRIT_HISTORIES/{Turn.Epoch}`. Never overwrites: a history, once written, is what builds of
  * this epoch must keep replaying. Run it when an epoch starts or a new shape appears:
  *
  * {{{./mill grit.job.test.runMain grit.job.replay.RecordJobHistories}}}
  */
object RecordJobHistories {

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

  /** Each shape, by name, recorded by running a run over a fresh world. */
  private def shapes: Vector[(String, History)] = {
    def record(
        name: String,
        cap: Option[String] = None,
        floor: Label = Label.Public,
        crashRecord: Boolean = false,
        crashModel: Boolean = false,
        shapes: Vector[ujson.Value] = Vector(),
        judged: Vector[Vector[Double]] = Vector(),
        declassing: Boolean = false,
        occasions: Boolean = false
    )(run: (World, InMemoryDurable) => WorkflowId): (String, History) = {
      val w = new World(
        cap,
        floor,
        crashRecord = crashRecord,
        crashModel = crashModel,
        shapes = shapes,
        judged = screened(judged*),
        declassing = declassing,
        occasions = occasions
      )
      val id = run(w, w.durable)
      name -> History("run", id, Turn.Epoch, "recorded", w.durable.history(id))
    }

    /** A run of [[Declassifier]] over a world [[World.declassified]], its classifier answering
      * the bench's two examples with `bench`, then the declassify's judgments with `leaks`.
      */
    def declassifying(name: String, bench: Vector[Vector[Double]], leaks: Vector[Double]*) =
      record(name, floor = Declassing, judged = bench ++ leaks, declassing = true) { (w, d) =>
        w.declassified()
        val turn = w.started(w.declared("declassify", 1))
        d.run(turn.workflowId)(Run.body(w.env(), dreamingJobs(new Declassifier(1))))
        turn.workflowId
      }
    // Each example's answers of the two signals, absent then present: the accept example
    // passes, the refuse example is refused; or the accept example is refused too.
    val passing = Vector(Vector(0.0, 0.9), Vector(0.9, 0.9))
    val failing = Vector(Vector(0.9, 0.9), Vector(0.9, 0.9))

    /** A run of `probing(1)` over `w`'s schedule `key` with the count `n`. */
    def probed(w: World, d: InMemoryDurable, n: Int, key: String = "probe"): WorkflowId = {
      val turn = w.started(w.declared(key, n))
      d.run(turn.workflowId)(Run.body(w.env(), jobsOf(probing(1))))
      turn.workflowId
    }
    Vector(
      record("run-replied") { (w, d) =>
        val turn = w.started(w.declared("standup", 3))
        d.run(turn.workflowId)(Run.body(w.env(), jobs(1)))
        turn.workflowId
      },
      record("run-posted") { (w, d) =>
        val turn = w.started(w.asked("thread", "C1/1.0", 2))
        d.run(turn.workflowId)(Run.body(w.env(), jobs(1)))
        turn.workflowId
      },
      record("run-superseded") { (w, d) =>
        val turn = w.started(w.asked("thread", "C1/1.0"))
        d.run(turn.workflowId)(Run.body(w.env(), jobs(2)))
        turn.workflowId
      },
      record("run-jobless") { (w, d) =>
        val turn = w.started(w.declared("standup"))
        d.run(turn.workflowId)(Run.body(w.env(), jobsOf()))
        turn.workflowId
      },
      record("run-unreadable") { (w, d) =>
        val turn = w.inbox
          .ingest(
            Origin.Task("remind", "main"),
            SourceId("v1"),
            Message.User("go"),
            Account.Grit,
            None
          )
          .fold(e => sys.error(s"$e"), identity)
        d.run(turn.workflowId)(Run.body(w.env(), jobs(1)))
        turn.workflowId
      },
      // The reply committed at v1 and the process died before the step was recorded; grit
      // came back at v2, and the step, run again, found the reply.
      record("run-replied-then-redeployed") { (w, d) =>
        val turn = w.started(w.asked("thread", "C1/1.0", 4))
        try d.run(turn.workflowId)(Run.body(w.env(new FakeJot(crashAfter = true)), jobs(1)))
        catch { case _: InMemoryDurable.Crash => "crashed" }
        d.run(turn.workflowId)(Run.body(w.env(), jobs(2)))
        turn.workflowId
      },
      // A job's moves (ADR 0068), each a shape its steps can leave.
      record("run-asked")((w, d) => probed(w, d, 1)),
      // A JSON ask whose first reply its schema refused, repaired once to an answer the
      // world's model gives nothing else, so a replay that asked it again would differ.
      record(
        "run-asked-json",
        shapes = Vector(ujson.Obj("answer" -> 3), ujson.Obj("answer" -> "repaired"))
      ) { (w, d) =>
        probed(w, d, 4)
      },
      // A judgment, its classifier answering each question of its kind.
      record("run-asked-judgment")((w, d) => probed(w, d, 5)),
      record("run-called") { (w, d) => w.serve(); probed(w, d, 2) },
      record("run-called-then-asked") { (w, d) => w.serve(); probed(w, d, 3) },
      record("run-call-unserved")((w, d) => probed(w, d, 2)),
      record("run-call-unclaimed") { (w, d) => w.serve(answers = false); probed(w, d, 2) },
      record("run-call-refused", floor = Label.at(Level.Internal)) { (w, d) =>
        w.serve()
        probed(w, d, 2)
      },
      // An ask made from what no summary model is cleared for: refused with its label.
      record("run-asked-uncleared", floor = Label.at(Level.Internal))((w, d) => probed(w, d, 1)),
      record("run-capped", cap = Some("0.0001")) { (w, d) =>
        // The day's spend is past the cap before the run asks.
        val _ = probed(w, d, 1, key = "earlier")
        probed(w, d, 1)
      },
      // The process died inside the first model call, and grit came back at v2: no move was
      // recorded, so the run is superseded.
      record("run-redeployed-before-moves", crashModel = true) { (w, d) =>
        val turn = w.started(w.declared("probe", 1))
        try d.run(turn.workflowId)(Run.body(w.env(), jobsOf(probing(1))))
        catch { case _: InMemoryDurable.Crash => "crashed" }
        d.run(turn.workflowId)(Run.body(w.env(), jobsOf(probing(2))))
        turn.workflowId
      },
      // A plugin's keeping job's keep, at an internal floor.
      record("run-kept", floor = Label.at(Level.Internal)) { (w, d) =>
        val turn = w.started(w.declared("tally", 2))
        d.run(turn.workflowId)(Run.body(w.env(), keepingJobs(new Noting(1))))
        turn.workflowId
      },
      // An occasion named, decided drafting and its turn started.
      record("run-occasioned", occasions = true) { (w, d) =>
        w.heardInRoom()
        val turn = w.started(w.declared("announce", 1))
        d.run(turn.workflowId)(Run.body(w.env(), keepingJobs(new Announcing(1))))
        turn.workflowId
      },
      record("run-dreamed") { (w, d) =>
        w.strand()
        val turn = w.started(w.declared("dream", 1))
        d.run(turn.workflowId)(Run.body(w.env(), dreamingJobs(new Dreamer(1))))
        turn.workflowId
      },
      // Two strands and a document of its own, summarised in one ask: its digest is v2, and
      // its shaped record lists the version shown.
      record("run-dreamed-many") { (w, d) =>
        w.strand()
        w.strand("C2")
        w.declareNotes()
        val turn = w.started(w.declared("dream", 1))
        d.run(turn.workflowId)(Run.body(w.env(), dreamingJobs(new Gatherer(1))))
        turn.workflowId
      },
      // A declassifying job's bench passes, then its declassify, each screen asking meta,
      // first, the absent signal and the present one, and the source meta and first. The first
      // attempt misses the present signal; its retry passes, no floor answer asking the source.
      declassifying(
        "run-declassified-retried",
        passing,
        Vector(0.0, 0.0, 0.0, 0.2),
        Vector(0.0, 0.0, 0.0, 0.9)
      ),
      // The first attempt's floor fires, so the source is asked before the retry, and does not
      // excuse it; the retry passes.
      declassifying(
        "run-declassified-sourced-first",
        passing,
        Vector(0.0, 0.5, 0.0, 0.9),
        Vector(0.0, 0.0),
        Vector(0.0, 0.0, 0.0, 0.9)
      ),
      // Only the retry's floor fires: the source is asked after it, and excuses it.
      declassifying(
        "run-declassified-sourced-after",
        passing,
        Vector(0.0, 0.0, 0.0, 0.2),
        Vector(0.0, 0.5, 0.0, 0.9),
        Vector(0.0, 0.5)
      ),
      // The bench fails, its accept example refused: the declassify is unchecked, asking nothing.
      declassifying("run-bench-failed", failing),
      // A run of work grit began earlier, found by its name and read as it ended, its reply.
      record("run-delegated") { (w, d) =>
        w.fixed("Fixed it.")
        val turn = w.started(w.declared("fix", 1))
        d.run(turn.workflowId)(Run.body(w.env(), jobsOf(delegating(1))))
        turn.workflowId
      },
      // The process died recording the ask's cost: its model call is recorded, its record not.
      // Coming back at another version, the run's reply step meets that move.
      record("run-moved-then-redeployed", crashRecord = true) { (w, d) =>
        val turn = w.started(w.declared("probe", 1))
        try d.run(turn.workflowId)(Run.body(w.env(), jobsOf(probing(1))))
        catch { case _: InMemoryDurable.Crash => "crashed" }
        turn.workflowId
      }
    )
  }
}
