package com.leagueplans.ui.dom.planning.details

import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class RepetitionsTextTest extends AnyFreeSpec with Matchers {
  "PropertyRows.parseRepetitions" - {
    "takes a comma only where it marks thousands" in {
      PropertyRows.parseRepetitions("1,000") shouldBe Right(1000)
      PropertyRows.parseRepetitions("×1,000") shouldBe Right(1000)
      PropertyRows.parseRepetitions("1,5") shouldBe Left("Type a whole number of times")
    }
  }
}
