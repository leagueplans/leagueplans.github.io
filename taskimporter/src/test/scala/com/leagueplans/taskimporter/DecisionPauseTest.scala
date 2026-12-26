package com.leagueplans.taskimporter

import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class DecisionPauseTest extends AnyFreeSpec with Matchers {
  /** Which of the decisions made at the given times are taken */
  private def taken(times: Double*): List[Double] = {
    var time = 0.0
    val pause = new DecisionPause(500, () => time)
    times.toList.filter { t =>
      time = t
      pause.allows()
    }
  }

  "DecisionPause" - {
    "takes the first decision straight away" in {
      taken(0) shouldBe List(0)
    }

    "ignores the second click of a double click" in {
      taken(1000, 1150) shouldBe List(1000)
    }

    "takes a decision made after the wait" in {
      taken(1000, 1499, 1500) shouldBe List(1000, 1500)
    }

    "doesn't wait longer because of what it ignored" in {
      taken(1000, 1400, 1600, 1900, 2100) shouldBe List(1000, 1600, 2100)
    }
  }
}
