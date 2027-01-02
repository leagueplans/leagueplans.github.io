package com.leagueplans.ui.dom.planning

import com.leagueplans.ui.dom.planning.details.{DetailsColumn, EditRequest, RowSelection, StepDetails}
import com.leagueplans.ui.dom.planning.drag.DragSession
import com.leagueplans.ui.dom.planning.plan.{CollapsedSteps, FocusController, HotkeyModifiers, PlanElement, StepHover}
import com.leagueplans.ui.dom.planning.plan.history.{PlanHistory, UndoToasts}
import com.leagueplans.ui.dom.planning.player.Visualiser
import com.leagueplans.ui.dom.planning.player.shop.ShopNavigation
import com.leagueplans.ui.dom.plans.{OpenPlan, PlanManager}
import com.leagueplans.ui.dom.planning.section.{RenderModeControl, SectionContext, SectionDef, SectionKey, Sections, SelectedSection}
import com.leagueplans.ui.model.plan.{Plan, Step}
import com.leagueplans.ui.model.player.{Cache, FocusContext, ViewerAccount}
import com.leagueplans.ui.model.status.StatusTracker
import com.leagueplans.ui.projection.client.{StepLoops, StepTimings, WorkerFailure}
import com.leagueplans.ui.projection.model.StepError
import com.leagueplans.ui.storage.local.PlanLocalStorage
import com.leagueplans.uicommon.dom.*
import com.raquo.airstream.core.{Observer, Signal}
import com.raquo.airstream.eventbus.EventBus
import com.raquo.airstream.state.{Val, Var}
import com.raquo.laminar.api.{L, enrichSource}
import com.raquo.laminar.codecs.BooleanAsAttrPresenceCodec

import scala.scalajs.js
import scala.scalajs.js.annotation.JSImport

object PlanningPage {
  /** @param planSwitcher names the plan and opens a list of plans to switch to. It starts the
    *                     sections' header.
    * @param locked whether the page is waiting to be replaced by another plan, which is being
    *               opened. Everything but the plan switcher is dimmed and can't be used.
    * @param projectionFailure why the plan can't be worked out, if it can't
    */
  def apply(
    manager: PlanManager,
    openPlan: OpenPlan,
    planStorage: PlanLocalStorage,
    planSwitcher: L.Element,
    locked: Signal[Boolean],
    loadingStatus: L.Element,
    settings: Signal[Plan.Settings],
    account: Var[ViewerAccount],
    history: PlanHistory,
    focusContext: FocusContext,
    timings: StepTimings,
    loops: StepLoops,
    focusController: FocusController,
    collapsedSteps: CollapsedSteps,
    stepsWithErrors: Signal[Map[Step.ID, List[StepError]]],
    storageStatus: Signal[StatusTracker.Status],
    projectionStatus: Signal[StatusTracker.Status],
    projectionFailure: Signal[Option[WorkerFailure]],
    cache: Cache,
    tooltip: Tooltip,
    contextMenu: ContextMenu,
    popover: Popover,
    modal: Modal,
    toastPublisher: ToastHub.Publisher
  ): L.Div = {
    val forester = history.forester
    val displayedState = DisplayedState(focusContext)
    val layout = ColumnLayout.load()
    val fieldEditRequests = EventBus[EditRequest]()
    var waitingEditRequest = Option.empty[EditRequest]
    val rowSelection = RowSelection()
    val sectionRequests = EventBus[SectionKey]()
    val viewedSection = Var(Option.empty[SectionDef])
    // The plan and step details stay mounted while hidden, so that the step tree keeps its scroll
    // position, and any drafts
    val isFullWidth = viewedSection.signal.map(_.exists(_.fullWidth)).distinct
    val hotkeysEnabled = Signal.combine(isFullWidth, locked).map(!_ && !_)
    // Changes made in Settings can be undone there too, though it hides the plan
    val undoEnabled = Signal.combine(hotkeysEnabled, viewedSection.signal, locked).map(
      (hotkeysEnabled, section, locked) => hotkeysEnabled || (section.exists(_.key == SectionKey.Settings) && !locked)
    ).distinct
    val dragSession = DragSession()
    val stepEditor = StepEditor(forester, focusContext, cache, settings)
    val undoToasts = UndoToasts(history, toastPublisher)
    val tips = PlanningTips.load()
    // The newcomers' hints read this, so the steps are only searched once per change
    val planHasEffects =
      forester.signal.map(_.nodes.valuesIterator.exists(_.directEffects.underlying.nonEmpty)).distinct
    val stepHover = StepHover()

    val currentPlan = Signal.combine(openPlan.name, forester.signal, settings).map(Plan(_, _, _))

    val planElement =
      PlanElement(
        openPlan.id,
        hotkeysEnabled,
        undoEnabled,
        tips,
        planHasEffects,
        history,
        focusContext,
        focusController,
        collapsedSteps,
        editingEnabled = Val(true),
        stepsWithErrors.map(_.keySet).distinct,
        editInDetails = request => {
          if (layout.isDetailsCollapsed) {
            // Nothing's listening until the details have rendered, so the field takes it as it appears.
            // They can still be there, if they're part way through collapsing.
            waitingEditRequest = Some(request)
            layout.toggleDetails()
          }
          fieldEditRequests.emit(request)
        },
        layout.detailsCollapsed,
        rowSelection,
        dragSession,
        stepEditor,
        stepHover,
        timings,
        loops,
        cache.items,
        cache.retiredItems,
        tooltip,
        contextMenu,
        modal,
        toastPublisher
      )

    val renderModeControl =
      focusContext.focus.splitOption(
        project = (_, stepSignal) => RenderModeControl(stepSignal, forester, timings, displayedState.renderMode, tooltip),
        ifEmpty = L.emptyNode
      )

    val visualiser =
      Visualiser(
        Sections.all,
        SectionContext(
          displayedState.displayedPlayer,
          displayedState.playerAtInsertion,
          displayedState.baseline,
          focusContext.focusID,
          stepEditor.effectObserver,
          stepEditor.effectEditor,
          stepEditor.requirementObserver,
          focusContext.focusID.changes.mapToUnit,
          settings,
          account,
          cache,
          tooltip,
          contextMenu,
          popover,
          modal,
          toastPublisher,
          undoToasts,
          dragSession,
          sectionRequests.writer,
          projectionStatus.map(_ == StatusTracker.Status.Busy).distinct,
          manager,
          openPlan,
          forester,
          focusController,
          stepHover,
          ShopNavigation()
        ),
        SelectedSection.load(planStorage),
        sectionRequests.events,
        Observer(SelectedSection.save(planStorage, _)),
        viewedSection.writer,
        locked,
        planSwitcher,
        L.child <-- isFullWidth.flatMapSwitch(isFullWidth =>
          if (isFullWidth) Val(L.emptyNode) else renderModeControl
        ),
        tooltip
      )

    val editorElement =
      focusContext.focus.splitOption(
        project = (_, stepSignal) =>
          StepDetails(
            cache,
            stepSignal,
            // The problems lag behind the step while they're recalculated, so any that no longer
            // match it are left out until they catch up
            Signal.combine(stepSignal, stepsWithErrors).map((step, stepsWithErrors) =>
              stepsWithErrors.getOrElse(step.id, List.empty).filter(_.source.isCurrentFor(step))
            ),
            forester,
            focusController,
            timings,
            loops,
            rowSelection,
            dragSession,
            settings,
            focusContext.playerBeforeCurrentFocus,
            stepEditor,
            focusContext.playersAroundFocusIfCurrent,
            fieldEditRequests.events,
            takeWaitingEditRequest = request => {
              val isWaiting = waitingEditRequest.contains(request)
              if (isWaiting) waitingEditRequest = None
              isWaiting
            },
            contextMenu,
            popover,
            undoToasts,
            tooltip,
            tips,
            planHasEffects,
            sectionRequests.writer
          ).amend(L.cls(Styles.editor)),
        ifEmpty = L.emptyNode
      )

    // The step details can only be expanded while a step is focused, and collapse when no step is
    val hasFocus = focusContext.focusID.map(_.nonEmpty).distinct

    val detailsColumn =
      DetailsColumn(
        layout,
        editorElement,
        hasFocus,
        tooltip
      )

    L.div(
      L.cls(Styles.page),
      L.cls(Styles.fullWidth) <-- isFullWidth,
      L.cls(Styles.locked) <-- locked,
      // One duration for the details' slides and fades, in the stylesheets and DetailsColumn
      L.onMountCallback { ctx =>
        ctx.thisNode.ref.style.setProperty("--details-animation", s"${ColumnLayout.detailsAnimation.toMillis}ms")
        ctx.thisNode.ref.style.setProperty("--collapsed-details-width", s"${ColumnLayout.collapsedWidth}px")
      },
      L.inContext(page =>
        Signal.combine(layout.planWidth, layout.expandedDetailsWidth) --> { (planWidth, expandedDetailsWidth) =>
          page.ref.style.setProperty("--plan-width", s"${planWidth}px")
          page.ref.style.setProperty("--expanded-details-width", s"${expandedDetailsWidth}px")
        }
      ),
      hasFocus --> (focused => if (!focused) layout.collapseDetails()),
      dragSession.binder,
      stepEditor.binder,
      HotkeyModifiers.detailsToggle(
        Signal.combine(hasFocus, hotkeysEnabled).map(_ && _),
        () => layout.toggleDetails()
      ),
      // The plan's storage is closed once another plan's picked, which isn't a problem to report
      L.child.maybe <-- Signal.combine(storageStatus, projectionFailure, locked).map((status, failure, locked) =>
        if (locked) None else PageBanner.reasonFor(status, failure)
      ).distinct.map(_.map(PageBanner(_, currentPlan).amend(L.cls(Styles.banner)))),
      visualiser.amend(L.cls(Styles.state)),
      planElement.amend(
        L.cls(Styles.plan),
        inert <-- locked,
        Splitter(
          () => layout.currentPlanWidth(),
          Observer(layout.resizePlan),
          onRelease = Observer(_ => layout.save())
        )
      ),
      detailsColumn.amend(L.cls(Styles.details), inert <-- locked),
      L.child.maybe <-- locked.map(Option.when(_)(L.div(L.cls(Styles.loadingStatus), loadingStatus)))
    )
  }

  @js.native @JSImport("/styles/planning/planningPage.module.css", JSImport.Default)
  private object Styles extends js.Object {
    val page: String = js.native
    val fullWidth: String = js.native
    val locked: String = js.native
    val loadingStatus: String = js.native
    val banner: String = js.native
    val state: String = js.native
    val plan: String = js.native
    val details: String = js.native
    val editor: String = js.native
  }

  private val inert = L.htmlAttr("inert", BooleanAsAttrPresenceCodec)
}
