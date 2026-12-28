package com.leagueplans.ui.dom.planning.plan

import com.leagueplans.codec.decoding.Decoder
import com.leagueplans.ui.dom.planning.forest.Forester
import com.leagueplans.ui.model.common.forest.Forest
import com.leagueplans.ui.model.plan.Step
import com.leagueplans.ui.model.player.item.RetiredItems
import com.leagueplans.ui.storage.model.PlanID
import com.leagueplans.uicommon.dom.ToastHub
import com.leagueplans.uicommon.utils.dom.DOMException
import com.leagueplans.uicommon.wrappers.Clipboard

import org.scalajs.dom.console

import scala.concurrent.duration.DurationInt
import scala.scalajs.js

object StepClipboard {
  /** The plan is the one that the steps came from. Their IDs don't say, as a copy of a plan has the same ones. */
  type Contents = (Clipboard.Operation, Forest[Step.ID, Step], PlanID)

  def apply(
    planID: PlanID,
    forester: Forester[Step.ID, Step],
    retiredItems: RetiredItems,
    toastPublisher: ToastHub.Publisher
  ): StepClipboard =
    new StepClipboard(planID, forester, retiredItems, toastPublisher, Clipboard[Contents]("step", Decoder.decodeMessage))
}

/** Copies, cuts and pastes steps along with their substeps */
final class StepClipboard(
  planID: PlanID,
  forester: Forester[Step.ID, Step],
  retiredItems: RetiredItems,
  toastPublisher: ToastHub.Publisher,
  clipboard: Clipboard[StepClipboard.Contents]
) {
  def isSupported: Boolean =
    clipboard.isSupported

  def copy(step: Step.ID): js.Promise[Unit] =
    write(step, Clipboard.Operation.Copy)

  /** The step is only moved once it's pasted */
  def cut(step: Step.ID): js.Promise[Unit] =
    write(step, Clipboard.Operation.Cut)

  /** Adds the steps on the clipboard as the last substeps of the parent */
  def paste(parent: Step.ID): js.Promise[Unit] =
    js.async(
      try js.await(clipboard.read()).foreach {
        case Right((operation, forest, source)) => handlePaste(parent, forest, operation, source)
        case Left(error) =>
          console.warn("Failed to read the step on the clipboard", error)
          reportFailure(
            "Couldn't paste the step",
            "It was copied from another version of the site. Reload every tab, then copy it again."
          )
      }
      catch { case DOMException.NotAllowed(_) =>
        reportFailure("Couldn't paste the step", "The browser didn't allow it. Let this site use the clipboard, then try again.")
      }
    )

  private def write(step: Step.ID, operation: Clipboard.Operation): js.Promise[Unit] =
    js.async(
      try js.await(clipboard.write((operation, forester.signal.now().subtree(step), planID)))
      catch { case DOMException.NotAllowed(_) =>
        reportFailure("Couldn't copy to the clipboard", "The browser didn't allow it. Try again after clicking on the page.")
      }
    )

  private def reportFailure(title: String, detail: String): Unit =
    toastPublisher.publish(ToastHub.Type.Error, 6.seconds, title, Some(detail))

  private def handlePaste(
    parent: Step.ID,
    forest: Forest[Step.ID, Step],
    operation: Clipboard.Operation,
    source: PlanID
  ): Unit =
    (operation, forest.roots) match {
      case (Clipboard.Operation.Cut, List(step)) if source == planID && forester.signal.now().contains(step) =>
        if (step == parent || forester.signal.now().ancestors(parent).contains(step))
          toastPublisher.publish(
            ToastHub.Type.Warning,
            5.seconds,
            "A step can't be pasted inside itself or one of its substeps"
          )
        else
          forester.move(step, parent)

      case _ =>
        // The steps may come from a tab that has older game data
        val regeneratedForest = retiredItems.replaceMerged(forest).map((_, step) => step.copy(id = Step.ID.generate()))
        forester.batch { batch =>
          regeneratedForest.roots.foreach(root =>
            regeneratedForest.get(root).foreach(
              batch.add(_, parent)
            )
          )
          regeneratedForest.foreachParent((parent, children) =>
            children.foreach(
              batch.add(_, parent.id)
            )
          )
        }
    }
}
