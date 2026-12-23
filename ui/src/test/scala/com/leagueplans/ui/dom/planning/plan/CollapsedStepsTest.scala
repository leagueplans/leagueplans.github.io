package com.leagueplans.ui.dom.planning.plan

import com.leagueplans.ui.model.plan.Step
import com.leagueplans.ui.storage.local.{LocalStorageStandIn, PlanLocalStorage}
import com.leagueplans.ui.storage.model.PlanID
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class CollapsedStepsTest extends AnyFreeSpec with Matchers {
  private val storageKey = "plan-collapsed-steps"
  private val List(stepA, stepB, stepC) = List("a", "b", "c").map(Step.ID.fromString)

  /** Loads what's stored for a plan with these steps, then runs `f` with it. Returns the result,
    * along with what's stored afterwards. */
  private def withCollapsed[T](stored: Option[String], steps: Step.ID*)(f: CollapsedSteps => T): (T, Option[String]) = {
    val (result, storage) = LocalStorageStandIn.during(stored.map(storageKey -> _).toList*)(
      f(CollapsedSteps(PlanLocalStorage(PlanID.fromString("plan")), steps.toSet))
    )
    (result, storage.get(storageKey))
  }

  "CollapsedSteps" - {
    "remembers the steps that were collapsed" in {
      val (_, stored) = withCollapsed(None, stepA, stepB, stepC) { collapsed =>
        collapsed.set(stepA, isCollapsed = true)
        collapsed.set(stepB, isCollapsed = true)
        collapsed.set(stepC, isCollapsed = true)
        collapsed.set(stepB, isCollapsed = false)
      }
      withCollapsed(stored, stepA, stepB, stepC)(collapsed =>
        List(stepA, stepB, stepC).map(collapsed.isCollapsed)
      )._1 shouldEqual List(true, false, true)
    }

    "stores nothing once every step is open" in {
      withCollapsed(Some("a"), stepA)(_.set(stepA, isCollapsed = false))._2 shouldEqual None
    }

    "forgets steps that are no longer in the plan" in {
      withCollapsed(Some("a,b"), stepA)(collapsed =>
        (collapsed.isCollapsed(stepA), collapsed.isCollapsed(stepB))
      ) shouldEqual ((true, false), Some("a"))
    }
  }
}
