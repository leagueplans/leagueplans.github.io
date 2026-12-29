package com.leagueplans.ui.dom.planning.plan.history

import com.leagueplans.ui.dom.planning.forest.Forester
import com.leagueplans.ui.model.common.forest.ForestHistory.Entry
import com.leagueplans.ui.model.plan.Step
import com.leagueplans.uicommon.dom.ToastHub
import com.leagueplans.uicommon.utils.dom.CommandKey

import scala.concurrent.duration.{DurationInt, FiniteDuration}

object UndoToasts {
  /** How long toasts for small changes, such as moving items, stay up */
  val brief: FiniteDuration = 4.seconds

  /** Shared by the toasts about changes to the plan, so that each replaces the last */
  private[history] val key: String = "plan-history"
}

/** Reports a change to the plan in a toast with an Undo button. The button only undoes the
  * change while it's still the latest one. Otherwise it would undo something newer.
  */
final class UndoToasts(forester: Forester[Step.ID, Step], toastPublisher: ToastHub.Publisher) {
  /** Makes a change, then reports it. If it turns out to make no difference, the toast says so
    * instead, and has no Undo button, as that would undo the change before.
    *
    * @param change what the warning calls the change if it can't be undone, such as "the deletion"
    * @param duration how long the toast stays up. Small changes, such as moving items, can use
    *                 [[UndoToasts.brief]], so that toasts don't pile up while they're being made.
    * @param edit makes the change, through the forester
    */
  def report(
    title: String,
    detail: Option[String] = None,
    change: String = "the change",
    duration: FiniteDuration = 8.seconds
  )(edit: => Unit): Unit =
    forester.track(edit) {
      case Some(entry) =>
        toastPublisher.publish(
          ToastHub.Type.Info,
          duration,
          title,
          detail,
          action = Some(ToastHub.Action("Undo", () => undo(entry, change))),
          // Undoing reports in a toast with the same key, which replaces this one
          key = Some(UndoToasts.key)
        )
      case None =>
        toastPublisher.publish(
          ToastHub.Type.Info,
          duration,
          "Nothing changed",
          detail = Some("The step already covers that"),
          key = Some(UndoToasts.key)
        )
    }

  private def undo(change: Entry[Step.ID, Step], description: String): Unit =
    if (forester.historyStatus.now().nextUndo.exists(_ eq change))
      forester.undo()
    else
      toastPublisher.publish(
        ToastHub.Type.Warning,
        15.seconds,
        s"Couldn't undo $description from here",
        detail = Some(s"You've made other changes since. Undo them first, with ${CommandKey.name}+Z."),
        key = Some("undo-refused")
      )
}
