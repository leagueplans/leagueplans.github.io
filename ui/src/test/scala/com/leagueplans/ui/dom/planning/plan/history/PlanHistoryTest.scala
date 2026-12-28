package com.leagueplans.ui.dom.planning.plan.history

import com.leagueplans.ui.dom.planning.forest.Forester
import com.leagueplans.ui.dom.planning.plan.history.PlanHistory.{Change, Outcome}
import com.leagueplans.ui.model.common.forest.Forest
import com.leagueplans.ui.model.plan.{Completion, Plan, Step}
import com.leagueplans.ui.model.player.mode.{Armageddon, GridMaster, MainGame, Mode}
import com.leagueplans.ui.storage.model.{Rename, StepUpdates}
import com.raquo.airstream.core.{Observer, Transaction}
import com.raquo.airstream.ownership.ManualOwner
import org.scalatest.Assertion
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

import scala.util.Using

final class PlanHistoryTest extends AnyFreeSpec with Matchers {
  private val parent = Step("parent")
  private val child = Step("child")
  private val plan = Plan("Plan", Forest.empty, mode(MainGame), Completion.none)

  private def mode(mode: Mode): Plan.Settings =
    Plan.Settings.Deferred(mode)

  private final class Page(using ManualOwner) {
    var saved: List[StepUpdates | Plan.Settings | Rename] = List.empty
    var outcomes: List[Outcome] = List.empty
    val history: PlanHistory = PlanHistory(plan, Observer(update => saved :+= update))
    // Only up to date while something is listening
    history.forester.signal.foreach(_ => ())
    history.outcomes.foreach(outcome => outcomes :+= outcome)

    def now: Plan = Plan(history.name.now(), history.forester.signal.now(), history.settings.now(), Completion.none)
  }

  private def withPage(f: Page => Assertion): Assertion =
    Using(new ManualOwner)(owner => f(Page(using owner)))(using _.killSubscriptions()).get

  "PlanHistory" - {
    "undoes and redoes changes to the steps, settings, and name in the order they were made" in withPage { page =>
      import page.history
      val edits = List[() => Unit](
        () => history.changeSettings(mode(Armageddon)),
        () => history.forester.add(parent),
        () => history.rename("Renamed"),
        () => history.changeSettings(mode(GridMaster))
      )
      val states = edits.scanLeft(page.now) { (_, edit) => edit(); page.now }
      states.distinct should have size 5

      states.init.reverse.foreach { expected => history.undo(); page.now shouldEqual expected }
      states.tail.foreach { expected => history.redo(); page.now shouldEqual expected }
      page.saved should have size 12
      page.saved.collect { case rename: Rename => rename.name } shouldEqual List("Renamed", "Plan", "Renamed")
    }

    "does the same within a transaction" in withPage { page =>
      Transaction { _ =>
        page.history.rename("Renamed")
        page.history.changeSettings(mode(Armageddon))
        page.history.undo()
        page.history.undo()
        page.history.redo()
      }
      page.now shouldEqual plan.copy(name = "Renamed")
    }

    "ignores a name or settings that are the same as before" in withPage { page =>
      page.history.rename(plan.name)
      page.history.changeSettings(plan.settings)
      page.saved shouldBe empty
      page.history.status.now().nextUndo shouldBe None
    }

    "refuses to undo or redo over a change from another tab, which can't be undone itself" in withPage { page =>
      import page.history
      history.rename("Renamed")
      history.changeSettings(mode(Armageddon))
      history.inject(mode(GridMaster))
      history.undo()
      history.settings.now() shouldEqual mode(GridMaster)
      page.outcomes shouldEqual List(Outcome.UndoConflict(Change.Settings(mode(MainGame), mode(Armageddon))))

      history.undo()
      history.name.now() shouldEqual "Plan"
      history.inject(Rename("Elsewhere"))
      history.redo()
      history.name.now() shouldEqual "Elsewhere"
      page.outcomes.last shouldEqual Outcome.RedoConflict(Change.Name("Plan", "Renamed"))
      page.saved should have size 3
    }

    "track" - {
      /** Tracks edits, giving the IDs of the steps that each one's change added */
      def track(operations: (Forester[Step.ID, Step], (=> Unit) => Unit) => Unit): List[Option[Set[Step.ID]]] = {
        var tracked = List.empty[Option[Set[Step.ID]]]
        Using(new ManualOwner) { owner =>
          val history = PlanHistory(plan, Observer.empty)
          history.forester.signal.foreach(_ => ())(using owner)
          operations(history.forester, edit =>
            history.track(edit)(change => tracked :+= change.collect { case Change.Steps(change) => change.after.nodes.keySet.toSet })
          )
        }(using _.killSubscriptions()).get
        tracked
      }

      "gives the change that the edit recorded" in {
        track { (forester, track) =>
          forester.add(parent)
          track(forester.add(child))
        } shouldEqual List(Some(Set(child.id)))
      }

      "gives nothing when the edit made no difference" in {
        track { (forester, track) =>
          forester.add(parent)
          track(forester.update(parent))
        } shouldEqual List(None)
      }

      "waits for an edit made several transactions deep" in {
        track((forester, track) =>
          Transaction(_ => track(Transaction(_ => Transaction(_ => forester.add(child)))))
        ) shouldEqual List(Some(Set(child.id)))
      }

      "ignores edits made before and after it in the same transaction" in {
        track((forester, track) =>
          Transaction { _ =>
            forester.add(parent)
            track(forester.update(parent))
            forester.add(child)
          }
        ) shouldEqual List(None)
      }
    }
  }
}
