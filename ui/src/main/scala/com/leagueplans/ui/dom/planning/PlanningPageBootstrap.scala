package com.leagueplans.ui.dom.planning

import com.leagueplans.ui.dom.planning.plan.history.PlanHistory
import com.leagueplans.ui.dom.planning.plan.{CollapsedSteps, FocusController}
import com.leagueplans.ui.dom.plans.{LoadingStatus, OpenPlan, PlanManager, PlanSwitcher}
import com.leagueplans.ui.model.plan.Plan
import com.leagueplans.ui.model.player.{Cache, FocusContext, ViewerAccount}
import com.leagueplans.ui.model.status.StatusTracker
import com.leagueplans.ui.projection.client.ProjectionClient
import com.leagueplans.ui.storage.client.PlanSubscription
import com.leagueplans.ui.storage.local.{PlanLocalStorage, ViewerAccountStorage}
import com.leagueplans.ui.storage.model.{Rename, StepUpdates}
import com.leagueplans.uicommon.dom.{ContextMenu, Modal, Popover, ToastHub, Tooltip}
import com.raquo.airstream.core.{Observer, Signal, Transaction}
import com.raquo.airstream.state.{Val, Var}
import com.raquo.laminar.api.{L, enrichSource, eventPropToProcessor}


object PlanningPageBootstrap {
  /** @param onNewPlan called when the user asks to make a new plan, from the plan switcher
    * @param onImport called when the user asks to import a plan file, from the plan switcher
    */
  def apply(
    manager: PlanManager,
    initialPlan: Plan,
    subscription: PlanSubscription,
    statusTracker: StatusTracker,
    cache: Cache,
    tooltip: Tooltip,
    contextMenu: ContextMenu,
    popover: Popover,
    modal: Modal,
    toastPublisher: ToastHub.Publisher,
    onNewPlan: () => Unit,
    onImport: () => Unit
  ): L.Div = {
    val account = Var(ViewerAccountStorage.load())
    // Nothing is saved for this, as it's done each time a plan is opened
    val initialSteps = cache.retiredItems.replaceMerged(initialPlan.steps)
    val projectionClient = ProjectionClient(initialSteps, initialPlan.settings, account.now(), cache.retiredItems)
    val timings = projectionClient.timings


    val history = PlanHistory(
      initialPlan.copy(steps = initialSteps),
      // The subscription only hears of changes made in other tabs
      save = Observer { update =>
        subscription.save(update)
        update match {
          // So that the plan switcher lists the new name. Saving waits for the transaction that this runs
          // in to end, so this does too, or the list would be read before the name is saved.
          case _: Rename => Transaction(_ => manager.refreshPlans()): Unit
          case _ => ()
        }
      }
    )
    val forester = history.forester
    val (focusedStep, focusController) = FocusController(forester)
    val planStorage = PlanLocalStorage(subscription.planID)

    val openPlan = OpenPlan(
      subscription.planID,
      history.name,
      history.rename,
      changeMode = mode => history.changeSettings(Plan.Settings.Deferred(mode))
    )

    // Once the user picks another plan, this one stays on the page, locked, until that one's ready
    val locked = manager.state.map {
      case PlanManager.State.Open(_, open) => open != subscription
      case _ => true
    }.distinct
    // Names the plan being opened in its place, if there is one
    val current = Signal.combine(manager.state, history.name).map((state, ownName) =>
      PlanSwitcher.toCurrent(state).filter((id, _) => id != subscription.planID).orElse(Some((subscription.planID, ownName)))
    )

    PlanningPage(
      manager,
      openPlan,
      planStorage,
      PlanSwitcher(manager, current, popover, modal, tooltip, onNewPlan, onImport),
      locked,
      LoadingStatus(manager.state, Val(LoadingStatus.GameData.Loaded)),
      history.settings,
      account,
      history,
      // The account applies at once; the worker's problems catch up when it's worked them out
      FocusContext(
        focusedStep,
        forester.signal,
        Signal.combine(projectionClient.projection, account.signal).map(_.withAccount(_))
      ),
      timings,
      projectionClient.loops,
      focusController,
      CollapsedSteps(planStorage, initialSteps.nodes.keySet),
      projectionClient.stepsWithErrors,
      subscription.status,
      projectionClient.projectionsStatus,
      projectionClient.failure,
      cache,
      tooltip,
      contextMenu,
      popover,
      modal,
      toastPublisher
    ).amend(
      // Subscription events
      subscription.updates.collect { case StepUpdates(updates) => updates.map(cache.retiredItems.replaceMerged) } --> Observer(forester.inject),
      subscription.updates.collect { case update: (Plan.Settings | Rename) => update } --> Observer(history.inject),
      // Projection notifications
      forester.updates --> Observer(projectionClient.applyForestUpdates),
      history.settings.changes --> Observer(projectionClient.updateSettings),
      focusedStep.changes --> Observer(projectionClient.changeFocus),
      L.windowEvents(_.onStorage).filter(ViewerAccountStorage.isChangedBy).mapTo(ViewerAccountStorage.load()) --> account,
      account.signal.changes --> Observer { (account: ViewerAccount) =>
        // Not when another tab has just saved it, or the two could go on answering each other
        if (account != ViewerAccountStorage.load()) ViewerAccountStorage.save(account)
        projectionClient.updateAccount(account)
      },
      projectionClient.projectionsStatus --> Observer(statusTracker.set(ProjectionClient.projectionStatusKey, _)),
      projectionClient.errorDetectionStatus --> Observer(statusTracker.set(ProjectionClient.errorDetectionStatusKey, _)),
      // Clean up
      L.onUnmountCallback { _ =>
        subscription.close()
        projectionClient.close()
        // Otherwise the footer would keep this plan's statuses while another loads, or none is open
        statusTracker.set(ProjectionClient.projectionStatusKey, StatusTracker.Status.Idle)
        statusTracker.set(ProjectionClient.errorDetectionStatusKey, StatusTracker.Status.Idle)
      }
    )
  }
}
