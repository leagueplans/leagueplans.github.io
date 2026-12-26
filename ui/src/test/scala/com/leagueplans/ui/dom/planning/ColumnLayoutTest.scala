package com.leagueplans.ui.dom.planning

import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class ColumnLayoutTest extends AnyFreeSpec with Matchers {
  "ColumnLayout" - {
    "fitting the columns to the window" - {
      "keeps the widths the user chose where there's room" in {
        ColumnLayout.fit(plan = 565, details = 350, windowWidth = 1920).toTuple shouldBe 565 -> 350
        ColumnLayout.fit(plan = 565, details = 350, windowWidth = 1280).toTuple shouldBe 565 -> 350
        ColumnLayout.fit(plan = 640, details = 620, windowWidth = 1920).toTuple shouldBe 640 -> 620
      }

      "narrows the step details first" in {
        ColumnLayout.fit(plan = 640, details = 620, windowWidth = 1440).toTuple shouldBe 640 -> 440
        ColumnLayout.fit(plan = 640, details = 620, windowWidth = 1280).toTuple shouldBe 640 -> 280
      }

      "narrows the plan once the step details are as narrow as they go" in {
        ColumnLayout.fit(plan = 640, details = 620, windowWidth = 1101).toTuple shouldBe 481 -> 260
      }

      "gives the plan the step details' room where they sit under it" in {
        ColumnLayout.fit(plan = 565, details = 350, windowWidth = 1100).plan shouldBe 565
        ColumnLayout.fit(plan = 640, details = 350, windowWidth = 960).plan shouldBe 600
      }

      "keeps each column within its limits" in {
        for {
          plan <- List(0, 240, 640, 2000)
          details <- List(0, 260, 620, 2000)
          windowWidth <- List(320, 960, 1100, 1101, 1920)
        } {
          val shown = ColumnLayout.fit(plan, details, windowWidth)
          ColumnLayout.planWidths should contain(shown.plan)
          ColumnLayout.detailsWidths should contain(shown.details)
        }
      }
    }
  }
}
