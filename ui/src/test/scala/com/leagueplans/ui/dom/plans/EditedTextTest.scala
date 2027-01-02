package com.leagueplans.ui.dom.plans

import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

import scala.scalajs.js.Date

final class EditedTextTest extends AnyFreeSpec with Matchers {
  // Months count from zero, as they do in JavaScript
  private val now = new Date(2026, 9, 10, 22, 30)

  "EditedText" - {
    "says today, with the time" in {
      EditedText.format(new Date(2026, 9, 10, 21, 14), now) shouldEqual "today, 21:14"
    }

    "pads the hours and minutes" in {
      EditedText.format(new Date(2026, 9, 10, 0, 5), now) shouldEqual "today, 00:05"
    }

    "says yesterday for any time on the previous calendar day, however few hours ago" in {
      EditedText.format(new Date(2026, 9, 9, 9, 2), now) shouldEqual "yesterday, 09:02"
      EditedText.format(new Date(2026, 9, 9, 23, 59), now) shouldEqual "yesterday, 23:59"
    }

    "gives the date for anything earlier" in {
      EditedText.format(new Date(2026, 9, 2, 12, 0), now) shouldEqual "2 Oct 2026"
      EditedText.format(new Date(2025, 10, 12, 8, 0), now) shouldEqual "12 Nov 2025"
    }

    "treats a time in the future as today" in {
      EditedText.format(new Date(2026, 9, 11, 1, 0), now) shouldEqual "today, 01:00"
    }
  }
}
