package com.leagueplans.ui.dom.planning.details

import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class TimingRowsTest extends AnyFreeSpec with Matchers {
  "TimingRows.parseRepetitions" - {
    "reads a number of times, with or without the sign the row shows" in {
      TimingRows.parseRepetitions(" 5 ") shouldBe Right(5)
      TimingRows.parseRepetitions("×5") shouldBe Right(5)
      TimingRows.parseRepetitions("x 5") shouldBe Right(5)
    }

    "accepts from once to the most the planner can keep up with" in {
      TimingRows.parseRepetitions("0").isLeft shouldBe true
      TimingRows.parseRepetitions("1") shouldBe Right(1)
      TimingRows.parseRepetitions("10000") shouldBe Right(10000)
      TimingRows.parseRepetitions("10001").isLeft shouldBe true
    }

    "rejects anything but a whole number" in {
      TimingRows.parseRepetitions("").isLeft shouldBe true
      TimingRows.parseRepetitions("2.5").isLeft shouldBe true
    }
  }
}
