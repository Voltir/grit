package grit.core.host

import grit.core.agent.SubagentFixtures.{ok, scratch}
import grit.core.id.{ConversationId, TurnRef, TurnSeq}
import grit.core.place.{Directory, Repository, WorkName}
import grit.core.store.Origin

import utest.*

object MachinesTests extends TestSuite {

  private val desktop = ok(MachineName.of("desktop"))
  private val laptop = ok(MachineName.of("laptop"))
  private val other = ok(Repository.of("other"))
  private val run = ok(WorkName.of("w1"))
  private val parent = TurnRef(ConversationId("c1"), TurnSeq(1L))
  private val tui = Origin.Tui(ok(Directory.of("/home/a/repo")), "s1")

  /** `scratch` on the laptop, every other repository on the desktop's engine. */
  private val split = ok(Machines.of(desktop, Vector(scratch -> laptop), Map(laptop -> 2)))

  val tests = Tests {
    test("a run of work, and a child spawned within its repository's place, run on its machine") {
      Vector(
        Origin.Work(scratch, run),
        Origin.Spawned(parent, run, scratch.place),
        Origin.Spawned(parent, run, Origin.Work(scratch, run).place)
      ).map(o => split.of(o.room)) ==> Vector(laptop, laptop, laptop)
    }

    test("every other origin runs on the engine's machine") {
      Vector(
        Origin.Work(other, run),
        Origin.Spawned(parent, run, tui.room),
        tui,
        Origin.Task("digest", "r1")
      ).map(o => split.of(o.room)) ==> Vector(desktop, desktop, desktop, desktop)
    }

    test("every machine is the engine's and each holding a repository") {
      split.all ==> Set(desktop, laptop)
      Machines.on(desktop).all ==> Set(desktop)
    }

    test("a repository held on two machines is refused, naming both") {
      Machines.of(desktop, Vector(scratch -> laptop, scratch -> desktop), Map(laptop -> 1)) ==>
        Left("the repository scratch is held on two machines, laptop and desktop")
    }

    test("a machine other than the engine's holding a repository with no run limit is refused") {
      Machines.of(desktop, Vector(scratch -> laptop), Map.empty) ==>
        Left("the machine laptop holds a repository and has no run limit")
    }

    test("a run limit below 1 is refused, naming it") {
      Machines.of(desktop, Vector(scratch -> laptop), Map(laptop -> 0)) ==>
        Left("the machine laptop's run limit, 0, is below 1")
    }

    test("a run limit for the engine's machine is refused") {
      Machines.of(desktop, Vector(scratch -> desktop), Map(desktop -> 1)) ==>
        Left("the engine's machine desktop takes no run limit: its queue has none")
    }

    test("a machine with a run limit and no repository is declared, and among every machine") {
      val server = ok(MachineName.of("server"))
      Machines
        .of(desktop, Vector(scratch -> laptop), Map(laptop -> 1, server -> 2))
        .map(m => (m.all, m.of(scratch.place), m.of(other.place))) ==>
        Right((Set(desktop, laptop, server), laptop, desktop))
    }

    test("a repository held on the engine's machine needs no run limit") {
      Machines.of(desktop, Vector(scratch -> desktop), Map.empty).map(_.of(scratch.place)) ==>
        Right(desktop)
    }

    test("a machine's name is a slug of at most 32 characters, which may start with a digit") {
      Vector("a" * 32, "7desk", "a" * 33, "Desktop", "", "-desk").map(
        MachineName.of(_).map(MachineName.value)
      ) ==> Vector(
        Right("a" * 32),
        Right("7desk"),
        Left(s"a machine's name is over 32 characters: ${"a" * 33}"),
        Left("a machine's name holds 'D', not a lowercase letter, a digit or '-': Desktop"),
        Left("a machine's name is empty"),
        Left("a machine's name starts with '-': -desk")
      )
    }
  }
}
