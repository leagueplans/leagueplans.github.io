package com.leagueplans.ui.dom.planning.plan.history

import com.leagueplans.common.model.Skill
import com.leagueplans.ui.dom.planning.forest.Forester
import com.leagueplans.ui.model.common.forest.Forest
import com.leagueplans.ui.model.plan.{Plan, Requirement, Step}
import com.leagueplans.ui.model.player.mode.MainGame
import com.leagueplans.ui.model.player.skill.Level
import com.leagueplans.uicommon.dom.ToastHub
import com.raquo.airstream.core.Observer
import com.raquo.airstream.eventbus.EventBus
import com.raquo.airstream.ownership.ManualOwner
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

import scala.scalajs.js

final class UndoToastsTest extends AnyFreeSpec with Matchers {
  private val step = Step("step")

  /** Reports each edit in turn, then gives the toasts and the forester */
  private def report(edits: (Forester[Step.ID, Step] => Unit)*): (List[ToastHub.Toast], Forester[Step.ID, Step]) = {
    val owner = new ManualOwner
    val bus = EventBus[ToastHub.Toast]()
    var toasts = List.empty[ToastHub.Toast]
    bus.events.foreach(toast => toasts :+= toast)(using owner)
    val history = PlanHistory(
      Plan("Plan", Forest.from(Map(step.id -> step), Map.empty, List(step.id)), MainGame.settings),
      Observer.empty
    )
    val forester = history.forester
    forester.signal.foreach(_ => ())(using owner)
    val undoToasts = UndoToasts(history, ToastHub.Publisher(bus.writer))

    edits.zipWithIndex.foreach((edit, i) => undoToasts.report(s"Change ${i + 1}")(edit(forester)))
    (toasts, forester)
  }

  private def describe(text: String)(forester: Forester[Step.ID, Step]): Unit =
    forester.update(step.id, _.deepCopy(description = text))

  private def require(level: Int)(forester: Forester[Step.ID, Step]): Unit =
    forester.update(step.id, s =>
      s.deepCopy(requirements = Requirement.addTo(s.requirements, Requirement.SkillLevel(Skill.Attack, Level(level))))
    )

  /** Refusing to undo names the shortcut's key, which depends on the browser's platform */
  private def withWindow(run: => Unit): Unit = {
    val global = js.Dynamic.global.globalThis
    global.window = js.Dynamic.literal(navigator = js.Dynamic.literal(platform = "Win32"))
    try run
    finally js.special.delete(global, "window")
  }

  "UndoToasts" - {
    "undoes the change it reports" in {
      val (toasts, forester) = report(describe("a"), describe("b"))
      toasts.map(_.title) shouldBe List("Change 1", "Change 2")
      toasts.last.action.map(_.label) shouldBe Some("Undo")
      toasts.last.action.foreach(_.run())
      forester.signal.now().nodes(step.id).description shouldBe "a"
    }

    "doesn't undo a change made since" in {
      val (toasts, forester) = report(describe("a"), describe("b"))
      withWindow(toasts.head.action.foreach(_.run()))
      forester.signal.now().nodes(step.id).description shouldBe "b"
    }

    "says when a change made no difference, rather than offering to undo the one before" in {
      val (toasts, _) = report(require(20), describe("a"), require(10))
      toasts.map(_.title) shouldBe List("Change 1", "Change 2", "Nothing changed")
      toasts.last.detail shouldBe Some("The step already covers that.")
      toasts.last.action shouldBe None
    }

    "offers no undo when the first change made no difference" in {
      val (toasts, _) = report(describe("step"))
      toasts.map(toast => (toast.title, toast.action)) shouldBe List(("Nothing changed", None))
    }
  }
}
