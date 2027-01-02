package com.leagueplans.ui.projection.client

import com.leagueplans.ui.model.plan.Step
import com.leagueplans.ui.projection.model.StepTiming
import com.raquo.airstream.core.Signal
import com.raquo.airstream.ownership.ManualOwner
import com.raquo.airstream.state.{Val, Var}
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

import scala.concurrent.duration.Duration
import scala.util.Using

final class StepTimingsTest extends AnyFreeSpec with Matchers {
  "StepTimings" - {
    val once = Step.ID.fromString("once")
    val often = Step.ID.fromString("often")
    val timings = StepTimings(
      Val(Map(once -> StepTiming.unknown.copy(totalReps = 1), often -> StepTiming.unknown.copy(totalReps = 5))),
      endTime = Val(Duration.Zero)
    )

    "follows a step that changes" in
      Using(new ManualOwner) { owner =>
        val step = Var(once)
        val reps = timings.get(step.signal).map(_.totalReps).observe(using owner)
        reps.now() shouldBe 1
        step.set(often)
        reps.now() shouldBe 5
        step.set(Step.ID.fromString("new"))
        reps.now() shouldBe StepTiming.unknown.totalReps
      }(using _.killSubscriptions()).get

    "is right when the plan changes and the step follows within that change, as an undo does" in
      Using(new ManualOwner) { owner =>
        given ManualOwner = owner
        val step = Var(once)
        val plan = Var("before")
        // The focus moves while the page is still taking in the change to the plan
        plan.signal.changes.foreach(_ => step.set(often)): Unit
        val seen = Signal.combine(step.signal, plan.signal, timings.get(step.signal)).map((id, plan, timing) =>
          (id, plan, timing.totalReps)
        ).observe
        plan.set("after")
        seen.now() shouldBe (often, "after", 5)
      }(using _.killSubscriptions()).get
  }
}
