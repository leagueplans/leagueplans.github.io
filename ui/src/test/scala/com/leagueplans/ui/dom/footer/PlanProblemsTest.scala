package com.leagueplans.ui.dom.footer

import com.leagueplans.ui.model.status.StatusTracker.Status
import com.leagueplans.ui.projection.client.ProjectionClient.ProblemsFound
import com.raquo.airstream.ownership.ManualOwner
import com.raquo.airstream.state.Var
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class PlanProblemsTest extends AnyFreeSpec with Matchers {
  "PlanProblems" - {
    "says nothing about a plan with no problems, or when there's no plan" in {
      PlanProblems.describe(Status.Idle, Status.Idle) shouldBe None
    }

    "says when the plan has problems" in {
      PlanProblems.describe(Status.Idle, ProblemsFound) shouldBe Some("Problems in this plan")
    }

    "says when the plan couldn't be checked, rather than that it has problems" in {
      PlanProblems.describe(Status.Idle, Status.Failed("a bug")) shouldBe
        Some("Couldn't check this plan for problems. Reload the page.")
    }

    "says when the character couldn't be worked out, whatever the check found" in {
      List(Status.Idle, ProblemsFound, Status.Failed("a bug")).map(PlanProblems.describe(Status.Failed("a bug"), _)).distinct shouldBe
        List(Some("Couldn't work out your character. Reload the page."))
    }

    "keeps the last outcome while the plan is checked again" in {
      val owner = ManualOwner()
      val status = Var[Status](Status.Busy)
      val settled = PlanProblems.settled(status.signal).observe(using owner)
      PlanProblems.describe(Status.Idle, settled.now()) shouldBe None
      status.set(ProblemsFound)
      status.set(Status.Busy)
      settled.now() shouldBe ProblemsFound
      status.set(Status.Idle)
      settled.now() shouldBe Status.Idle
      owner.killSubscriptions()
    }
  }
}
