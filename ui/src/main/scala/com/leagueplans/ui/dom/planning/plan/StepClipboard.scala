package com.leagueplans.ui.dom.planning.plan

import com.leagueplans.codec.decoding.Decoder
import com.leagueplans.ui.dom.QuotedName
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

  /** Shared by the toasts about the clipboard, so that each replaces the last */
  private val toastKey = "step-clipboard"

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
  import StepClipboard.toastKey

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
            "The step was copied from another version of the site. Reload every tab, then copy the step again."
          )
      }
      catch { case DOMException.NotAllowed(_) =>
        reportFailure("Couldn't paste the step", "The browser didn't allow pasting. Let this site use the clipboard, then try again.")
      }
    )

  private def write(step: Step.ID, operation: Clipboard.Operation): js.Promise[Unit] =
    js.async(
      try {
        val steps = forester.signal.now().subtree(step)
        js.await(clipboard.write((operation, steps, planID)))
        steps.nodes.get(step).foreach(copied => reportWritten(copied.description, operation))
      }
      catch { case DOMException.NotAllowed(_) =>
        reportFailure("Couldn't copy to the clipboard", "The browser didn't allow copying. Try again after clicking on the page.")
      }
    )

  private def reportFailure(title: String, detail: String): Unit =
    toastPublisher.publish(ToastHub.Type.Error, 15.seconds, title, Some(detail), key = Some(toastKey))

  /** Nothing else on the page shows that a step has been copied or cut */
  private def reportWritten(description: String, operation: Clipboard.Operation): Unit = {
    val (toastType, title) = operation match {
      case Clipboard.Operation.Copy => (ToastHub.Type.Success, s"Copied ${QuotedName(description)}")
      case Clipboard.Operation.Cut => (ToastHub.Type.Info, s"Paste ${QuotedName(description)} where you want it")
    }
    toastPublisher.publish(toastType, 4.seconds, title, key = Some(toastKey))
  }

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
            8.seconds,
            "Couldn't paste the step",
            Some("A step can't go inside itself or one of its substeps."),
            key = Some(toastKey)
          )
        else {
          forester.move(step, parent)
          // It may still be asking where to paste the step
          toastPublisher.dismiss(toastKey)
        }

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
