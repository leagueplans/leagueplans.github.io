package com.leagueplans.ui.dom.planning.details.repeat

import com.leagueplans.ui.projection.model.StepTiming
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class RepeatRowTest extends AnyFreeSpec with Matchers {
  "RepeatRow" - {
    "says how many times a step repeats, as its button shows only a number" in {
      def label(count: Int, totalReps: Int, insideLoop: Boolean): String =
        RepeatRow.countLabel(count, StepTiming.unknown.copy(totalReps = totalReps, insideLoop = insideLoop))

      label(1, totalReps = 1, insideLoop = false) shouldBe "Times to repeat: 1"
      label(5, totalReps = 5, insideLoop = false) shouldBe "Times to repeat: 5"
      label(5, totalReps = 5000, insideLoop = true) shouldBe "Times to repeat: 5, making 5,000 in its loop"
    }
  }
}
