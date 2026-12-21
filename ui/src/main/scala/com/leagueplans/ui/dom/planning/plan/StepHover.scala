package com.leagueplans.ui.dom.planning.plan

import com.leagueplans.ui.model.plan.Step
import com.raquo.airstream.state.Var

/** The steps the pointer is over, in the plan or on the map, so that each can point out where the
  * other's are
  */
final class StepHover {
  /** The step whose row in the plan is under the pointer */
  val inPlan: Var[Option[Step.ID]] = Var(None)

  /** The steps at the map's marker under the pointer */
  val onMap: Var[Set[Step.ID]] = Var(Set.empty)

  /** Called as a row stops being under the pointer, unless another already is */
  def leftRow(step: Step.ID): Unit =
    inPlan.update(current => if (current.contains(step)) None else current)
}
