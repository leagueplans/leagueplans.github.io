package com.leagueplans.ui.dom.planning.plan

import com.leagueplans.ui.dom.QuotedName
import com.leagueplans.ui.dom.planning.forest.Forester
import com.leagueplans.ui.dom.planning.plan.history.UndoToasts
import com.leagueplans.ui.model.plan.Step

/** Deletes a step, with its substeps, straight away. A toast says what was deleted and offers
  * to undo it. */
final class StepDeleter(
  forester: Forester[Step.ID, Step],
  focusController: FocusController,
  undoToasts: UndoToasts
) {
  def delete(step: Step.ID): Unit = {
    val forest = forester.signal.now()
    forest.nodes.get(step).foreach { deleted =>
      val substeps = forest.subtree(step).nodes.size - 1
      val andSubsteps = if (substeps == 0) "" else if (substeps == 1) " and its substep" else s" and its $substeps substeps"
      undoToasts.report(
        s"Deleted ${QuotedName(deleted.description)}$andSubsteps",
        change = "the deletion"
      ) {
        focusController.moveOutOf(step)
        forester.remove(step)
      }
    }
  }
}
