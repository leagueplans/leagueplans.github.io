package com.leagueplans.ui.dom.planning.plan

import com.leagueplans.ui.dom.planning.{PlanningTips, StepEditor}
import com.leagueplans.ui.dom.planning.details.{EditRequest, RowSelection}
import com.leagueplans.ui.dom.planning.drag.DragSession
import com.leagueplans.ui.dom.planning.plan.history.{PlanHistory, UndoController, UndoToasts}
import com.leagueplans.ui.model.plan.Step
import com.leagueplans.ui.model.player.FocusContext
import com.leagueplans.ui.model.player.item.RetiredItems
import com.leagueplans.common.model.Item
import com.leagueplans.ui.projection.client.{StepLoops, StepTimings}
import com.leagueplans.ui.storage.model.PlanID
import com.leagueplans.uicommon.dom.{ContextMenu, Modal, ToastHub, Tooltip}
import com.raquo.airstream.core.Signal
import com.raquo.laminar.api.L

import scala.scalajs.js
import scala.scalajs.js.annotation.JSImport

object PlanElement {
  /** @param planID tells steps cut from this plan from those cut from a copy of it
    * @param hotkeysEnabled whether the keyboard shortcuts act, which they shouldn't while the plan
    *                       is hidden
    * @param undoEnabled the same for undo and redo, which act on more than the steps
    * @param tips whether to show the hints for newcomers
    * @param planHasEffects whether any step in the plan has an effect
    * @param detailsCollapsed whether the step details are folded away, which a newcomer is asked to
    *                         open once they've selected a step
    */
  def apply(
    planID: PlanID,
    hotkeysEnabled: Signal[Boolean],
    undoEnabled: Signal[Boolean],
    tips: PlanningTips,
    planHasEffects: Signal[Boolean],
    history: PlanHistory,
    focusContext: FocusContext,
    focusController: FocusController,
    collapsedSteps: CollapsedSteps,
    editingEnabled: Signal[Boolean],
    stepsWithErrorsSignal: Signal[Set[Step.ID]],
    editInDetails: EditRequest => Unit,
    detailsCollapsed: Signal[Boolean],
    rowSelection: RowSelection,
    dragSession: DragSession,
    stepEditor: StepEditor,
    stepHover: StepHover,
    timings: StepTimings,
    loops: StepLoops,
    items: Item.ID => Item,
    retiredItems: RetiredItems,
    tooltip: Tooltip,
    contextMenu: ContextMenu,
    modal: Modal,
    toastPublisher: ToastHub.Publisher
  ): L.Div = {
    val forester = history.forester
    val newStepDraft = NewStepDraft(forester)
    val stepDeleter = StepDeleter(forester, focusController, UndoToasts(history, toastPublisher))
    val stepClipboard = StepClipboard(planID, forester, retiredItems, toastPublisher)
    val stepMover = StepMover(forester)
    val undoController = UndoController(history, focusController, toastPublisher)
    // Another tab can delete the focused step, which leaves its ID as the focus
    val focus = focusContext.focus.map(_.map(_.id)).distinct

    L.div(
      L.cls(Styles.plan),
      undoController.modifier,
      PlanHeader(focus, tooltip, modal, newStepDraft, stepDeleter, undoController).amend(
        L.cls(Styles.header)
      ),
      InteractiveForest(
        forester,
        focusContext,
        editingEnabled,
        stepsWithErrorsSignal,
        timings,
        loops,
        items,
        tooltip,
        contextMenu,
        focusController,
        collapsedSteps,
        stepMover,
        stepClipboard,
        dragSession,
        stepEditor,
        newStepDraft,
        stepHover
      ).amend(L.cls(Styles.steps)),
      PlanTips.emptyPlan(forester.signal, newStepDraft.position.map(_.nonEmpty)),
      PlanTips.firstStep(
        forester.signal,
        planHasEffects,
        newStepDraft.position.map(_.nonEmpty),
        focus.map(_.nonEmpty).distinct,
        detailsCollapsed,
        tips
      ),
      PlanTips.nextSteps(forester.signal, planHasEffects, tips),
      HotkeyModifiers(
        hotkeysEnabled,
        undoEnabled,
        focus,
        focusController,
        stepMover,
        stepClipboard,
        newStepDraft,
        stepDeleter,
        editDescription = _ => editInDetails(EditRequest.Description),
        undoController,
        rowSelection
      )
    )
  }

  @js.native @JSImport("/styles/planning/plan/plan.module.css", JSImport.Default)
  private object Styles extends js.Object {
    val plan: String = js.native
    val header: String = js.native
    val steps: String = js.native
  }
}
