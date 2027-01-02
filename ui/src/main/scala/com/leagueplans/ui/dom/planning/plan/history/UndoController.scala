package com.leagueplans.ui.dom.planning.plan.history

import com.leagueplans.ui.dom.planning.plan.FocusController
import com.leagueplans.ui.dom.planning.plan.history.PlanHistory.{Change, Outcome}
import com.leagueplans.uicommon.dom.ToastHub
import com.raquo.airstream.core.Signal
import com.raquo.laminar.api.{L, enrichSource, seqToModifier}

import scala.concurrent.duration.DurationInt
import scala.scalajs.js

/** Undoes and redoes changes to a plan, then focuses the affected step, if there is one, and reports
  * what happened */
final class UndoController(
  history: PlanHistory,
  focusController: FocusController,
  toastPublisher: ToastHub.Publisher
) {
  def undo(): Unit = history.undo()
  def redo(): Unit = history.redo()

  val undoLabel: Signal[Option[String]] =
    history.status.map(_.nextUndo.map(PlanChangeLabel.describe))

  val redoLabel: Signal[Option[String]] =
    history.status.map(_.nextRedo.map(PlanChangeLabel.describe))

  // Holding down the shortcut undoes many changes in quick succession. They're reported
  // together, in one toast that's updated as each change is undone.
  private val burstGapMillis = 1000
  private var burst = List.empty[Outcome]
  private var lastReported = Double.NegativeInfinity

  /** Mount this on the planning page */
  val modifier: L.Modifier[L.Element] =
    List(
      history.outcomes --> { outcome =>
        outcome match {
          case Outcome.Undone(change) => refocus(change); reportApplied(outcome)
          case Outcome.Redone(change) => refocus(change); reportApplied(outcome)
          case Outcome.UndoConflict(change) => reportConflict("undo", change)
          case Outcome.RedoConflict(change) => reportConflict("redo", change)
        }
      },
      // Once the plan is closed, an Undo button left on screen would do nothing
      L.onUnmountCallback(_ => toastPublisher.dismiss(UndoToasts.key))
    )

  private def refocus(change: Change): Unit =
    change match {
      case Change.Steps(change) => focusController.update((focus, forest) => UndoFocus.target(change, forest, focus))
      case _: (Change.Settings | Change.Name) => ()
    }

  private def reportApplied(outcome: Outcome): Unit = {
    val now = js.Date.now()
    burst = if (now - lastReported < burstGapMillis) burst :+ outcome else List(outcome)
    lastReported = now
    toastPublisher.publish(ToastHub.Type.Info, 4.seconds, describe(burst), key = Some(UndoToasts.key))
  }

  private def describe(outcomes: List[Outcome]): String =
    outcomes match {
      case List(Outcome.Undone(change)) => s"Undid: ${PlanChangeLabel.describe(change)}"
      case List(Outcome.Redone(change)) => s"Redid: ${PlanChangeLabel.describe(change)}"
      case _ =>
        val undos = outcomes.count(_.isInstanceOf[Outcome.Undone])
        val redos = outcomes.count(_.isInstanceOf[Outcome.Redone])
        List(
          Option.when(undos > 0)(s"undid ${changes(undos)}"),
          Option.when(redos > 0)(s"redid ${changes(redos)}")
        ).flatten.mkString(", ").capitalize
    }

  private def changes(count: Int): String =
    if (count == 1) "1 change" else s"$count changes"

  private def reportConflict(action: String, change: Change): Unit =
    toastPublisher.publish(
      ToastHub.Type.Warning,
      8.seconds,
      s"Couldn't $action: ${PlanChangeLabel.describe(change)}",
      detail = Some(change match {
        case _: Change.Steps => "Another tab has changed those steps since."
        case _: Change.Settings => "Another tab has changed the game mode since."
        case _: Change.Name => "Another tab has renamed the plan since."
      }),
      // Not shared with the other toasts about undoing, or holding down the shortcut would replace
      // this with a report of the next change before anyone could read it
      key = Some("undo-conflict")
    )
}
