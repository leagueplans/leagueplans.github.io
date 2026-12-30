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
  }
}
