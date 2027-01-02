package com.leagueplans.ui.dom.planning.details

import com.leagueplans.ui.model.plan.Duration
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

import scala.concurrent.duration.{DurationInt, Duration as ScalaDuration}

final class DurationTextTest extends AnyFreeSpec with Matchers {
  "DurationText.parse" - {
    "reads a bare number as seconds" in {
      DurationText.parse("90") shouldBe Right(Duration.seconds(90))
    }

    "reads hours, minutes and seconds in any combination" in {
      DurationText.parse("2m30s") shouldBe Right(Duration.seconds(150))
      DurationText.parse("1h 5m") shouldBe Right(Duration.seconds(3900))
      DurationText.parse(" 1H2M3S ") shouldBe Right(Duration.seconds(3723))
      DurationText.parse("45s") shouldBe Right(Duration.seconds(45))
    }

    "reads ticks" in {
      DurationText.parse("50t") shouldBe Right(Duration.ticks(50))
      DurationText.parse("50 ticks") shouldBe Right(Duration.ticks(50))
      DurationText.parse("1 tick") shouldBe Right(Duration.ticks(1))
    }

    "treats an empty box as no duration" in {
      DurationText.parse("") shouldBe Right(Duration.seconds(0))
      DurationText.parse("0") shouldBe Right(Duration.seconds(0))
    }

    "rejects text it can't read" in {
      DurationText.parse("soon").isLeft shouldBe true
      DurationText.parse("2m 30").isLeft shouldBe true
      DurationText.parse("2m 3m").isLeft shouldBe true
      DurationText.parse("50t 2s").isLeft shouldBe true
    }

    "rejects durations past the limits" in {
      DurationText.parse("6h") shouldBe Right(Duration.seconds(DurationText.maxSeconds))
      DurationText.parse("6h 1s").isLeft shouldBe true
      DurationText.parse("99999999999999999999").isLeft shouldBe true
      DurationText.parse(s"${DurationText.maxTicks}t") shouldBe Right(Duration.ticks(DurationText.maxTicks))
      DurationText.parse(s"${DurationText.maxTicks + 1}t").isLeft shouldBe true
    }
  }

  "DurationText.parseUncapped" - {
    "reads durations past a step's limits" in {
      DurationText.parseUncapped("7h") shouldBe Right(Duration.seconds(25200))
      DurationText.parseUncapped(s"${DurationText.maxTicks + 1}t") shouldBe Right(Duration.ticks(DurationText.maxTicks + 1))
    }

    "rejects durations too long to store" in {
      DurationText.parseUncapped("2147483647") shouldBe Right(Duration.seconds(Int.MaxValue))
      DurationText.parseUncapped("2147483648").isLeft shouldBe true
      DurationText.parseUncapped("2147483647t") shouldBe Right(Duration.ticks(Int.MaxValue))
      DurationText.parseUncapped("2147483648t").isLeft shouldBe true
    }
  }

  "DurationText.format" - {
    "writes seconds with the largest units first, leaving out zeros" in {
      DurationText.format(Duration.seconds(3723)) shouldBe "1h 2m 3s"
      DurationText.format(Duration.seconds(3600)) shouldBe "1h"
      DurationText.format(Duration.seconds(150)) shouldBe "2m 30s"
      DurationText.format(Duration.seconds(0)) shouldBe "0s"
    }

    "writes ticks as ticks" in {
      DurationText.format(Duration.ticks(50)) shouldBe "50t"
    }

    "writes text that parses back to the same duration" in {
      List(Duration.seconds(3723), Duration.seconds(59), Duration.ticks(7), Duration.seconds(21600)).foreach(d =>
        DurationText.parse(DurationText.format(d)) shouldBe Right(d)
      )
    }
  }

  "DurationText.formatElapsed" - {
    "starts with the largest unit, and gives every smaller one two digits" in {
      DurationText.formatElapsed(65.seconds) shouldBe "1m 05s"
      DurationText.formatElapsed(3600.seconds) shouldBe "1h 00m 00s"
      DurationText.formatElapsed(1.day + 2.hours + 3.minutes + 4.seconds) shouldBe "1d 02h 03m 04s"
    }

    "writes no time as seconds" in {
      DurationText.formatElapsed(ScalaDuration.Zero) shouldBe "00s"
    }

    "writes a time that never comes as infinity" in {
      DurationText.formatElapsed(ScalaDuration.Inf) shouldBe "∞"
      DurationText.formatElapsed(ScalaDuration.MinusInf) shouldBe "-∞"
    }
  }
}
