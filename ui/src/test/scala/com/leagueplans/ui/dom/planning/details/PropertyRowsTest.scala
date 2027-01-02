package com.leagueplans.ui.dom.planning.details

import com.leagueplans.ui.model.plan.Duration
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class PropertyRowsTest extends AnyFreeSpec with Matchers {
  "PropertyRows" - {
    "describing how long a step takes" - {
      "gives ticks in seconds as well" in {
        PropertyRows.describeDuration(Duration.ticks(1)) shouldBe "1 tick (1s)"
        PropertyRows.describeDuration(Duration.ticks(50)) shouldBe "50 ticks (30s)"
      }

      "says when the length is zero" in {
        PropertyRows.describeDuration(Duration.ticks(0)) shouldBe "No duration"
      }
    }

    "parseRepetitions" - {
      "reads a number of times, with or without the sign the row shows" in {
        PropertyRows.parseRepetitions(" 5 ") shouldBe Right(5)
        PropertyRows.parseRepetitions("×5") shouldBe Right(5)
        PropertyRows.parseRepetitions("x 5") shouldBe Right(5)
      }

      "accepts from once to the most the planner can keep up with" in {
        PropertyRows.parseRepetitions("0").isLeft shouldBe true
        PropertyRows.parseRepetitions("1") shouldBe Right(1)
        PropertyRows.parseRepetitions("10000") shouldBe Right(10000)
        PropertyRows.parseRepetitions("10001").isLeft shouldBe true
      }

      "rejects anything but a whole number" in {
        PropertyRows.parseRepetitions("").isLeft shouldBe true
        PropertyRows.parseRepetitions("2.5").isLeft shouldBe true
      }
    }
  }
}
