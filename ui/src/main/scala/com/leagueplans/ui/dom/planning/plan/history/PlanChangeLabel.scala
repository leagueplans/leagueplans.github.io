package com.leagueplans.ui.dom.planning.plan.history

import com.leagueplans.ui.dom.QuotedName
import com.leagueplans.ui.dom.planning.plan.history.PlanHistory.Change
import com.leagueplans.ui.model.plan.Plan

/** Describes a change to a plan, for example "Change game mode to Leagues V" */
object PlanChangeLabel {
  def describe(change: Change): String =
    change match {
      case Change.Steps(change) => StepChangeLabel.describe(change)
      case Change.Settings(_, Plan.Settings.Deferred(mode)) => s"Change game mode to ${mode.name}"
      case Change.Settings(_, _: Plan.Settings.Explicit) => "Change the plan's settings"
      case Change.Name(_, name) => s"Rename plan to ${QuotedName(name)}"
    }
}
