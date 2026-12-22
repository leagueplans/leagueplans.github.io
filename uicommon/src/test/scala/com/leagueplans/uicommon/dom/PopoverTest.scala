package com.leagueplans.uicommon.dom

import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class PopoverTest extends AnyFreeSpec with Matchers {
  "fitsWithin" - {
    val boundary = (start = 100.0, end = 500.0)

    "accepts a card with room after its anchor" in {
      Popover.fitsWithin(boundary, anchor = (100, 136), size = 300) shouldBe true
    }

    "accepts a card with room before its anchor" in {
      Popover.fitsWithin(boundary, anchor = (460, 496), size = 300) shouldBe true
    }

    "accepts a card that takes up all the room on one side" in {
      Popover.fitsWithin(boundary, anchor = (150, 200), size = 300) shouldBe true
      Popover.fitsWithin(boundary, anchor = (400, 450), size = 300) shouldBe true
    }

    "refuses a card with too little room on both sides" in {
      Popover.fitsWithin(boundary, anchor = (282, 318), size = 300) shouldBe false
    }
  }
}
