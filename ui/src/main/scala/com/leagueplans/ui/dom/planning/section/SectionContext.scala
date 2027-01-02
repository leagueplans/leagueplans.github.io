package com.leagueplans.ui.dom.planning.section

import com.leagueplans.ui.dom.planning.drag.DragSession
import com.leagueplans.ui.dom.planning.forest.Forester
import com.leagueplans.ui.dom.planning.plan.{FocusController, StepHover}
import com.leagueplans.ui.dom.planning.plan.history.UndoToasts
import com.leagueplans.ui.dom.planning.player.shop.ShopNavigation
import com.leagueplans.ui.dom.plans.{OpenPlan, PlanManager}
import com.leagueplans.ui.model.plan.{Effect, Plan, Requirement, Step}
import com.leagueplans.ui.model.player.{Cache, Player, ViewerAccount}
import com.leagueplans.uicommon.dom.{ContextMenu, Modal, Popover, ToastHub, Tooltip}
import com.raquo.airstream.core.{EventStream, Observer, Signal}
import com.raquo.airstream.state.Var

/** What a section needs from the planning page.
  *
  * @param displayedPlayer the player state chosen by the render mode
  * @param playerAtInsertion the state that new effects on the focused step are applied to. Check
  *                          requirements and preview multipliers against this, not the displayed
  *                          state, which may be from before the step or after its substeps.
  * @param baseline the state before the focused step, for showing what the step changed
  * @param focusID the focused step, if there is one
  * @param effectObserver adds effects to the focused step, if there is one
  * @param effectEditor changes the focused step's effects, if there is one, for what adding to the end of
  *                     them can't do
  * @param requirementObserver adds a requirement to the focused step, if there is one
  * @param focusChanges fires when a different step is focused. Sections use it to clear drafts
  *                     built from the old step's state, such as an open menu showing a stack's
  *                     quantity. Drafts that don't depend on the step, such as search text, stay.
  * @param account what's true of the viewer's account, which applies to every plan they open
  * @param popover shows a card anchored to something in the section, such as an item's card.
  *                Cards are built from the focused step's state, so they close when the focus
  *                changes.
  * @param undoToasts reports a change made from the section, with a button to undo it
  * @param dragSession what's being dragged on the page
  * @param openSection switches the planning page to a section, as if its icon in the rail were clicked
  * @param isRecalculating whether the player states are being recalculated, so the states on show
  *                        are about to change
  * @param planManager opens, creates and deletes plans
  * @param openPlan the plan that's open, and what can be done to it as a whole, such as renaming it
  * @param forester the plan's steps, for a section that shows the whole plan rather than the
  *                 player's state, such as the map
  * @param focusController changes which step is focused, for a section that lets steps be picked
  * @param stepHover the steps the pointer is over in the plan, and the map's
  * @param shopNavigation which page the Shops section is on, for other sections to open one
  */
final case class SectionContext(
  displayedPlayer: Signal[Player],
  playerAtInsertion: Signal[Player],
  baseline: Signal[Option[Player]],
  focusID: Signal[Option[Step.ID]],
  effectObserver: Signal[Option[Observer[Effect | Seq[Effect]]]],
  effectEditor: Signal[Option[(List[Effect] => List[Effect]) => Unit]],
  requirementObserver: Signal[Option[Observer[Requirement]]],
  focusChanges: EventStream[Unit],
  settings: Signal[Plan.Settings],
  account: Var[ViewerAccount],
  cache: Cache,
  tooltip: Tooltip,
  contextMenu: ContextMenu,
  popover: Popover,
  modal: Modal,
  toasts: ToastHub.Publisher,
  undoToasts: UndoToasts,
  dragSession: DragSession,
  openSection: Observer[SectionKey],
  isRecalculating: Signal[Boolean],
  planManager: PlanManager,
  openPlan: OpenPlan,
  forester: Forester[Step.ID, Step],
  focusController: FocusController,
  stepHover: StepHover,
  shopNavigation: ShopNavigation
)
