package com.leagueplans.ui.projection.model

import com.leagueplans.codec.decoding.Decoder
import com.leagueplans.codec.encoding.Encoder
import com.leagueplans.ui.projection.model.StepTiming.given
import org.scalatest.EitherValues
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

import scala.concurrent.duration.{Duration, DurationInt}

final class StepTimingTest extends AnyFreeSpec with Matchers with EitherValues {
  "StepTiming" - {
    "reaches the page as it was, even for a step that takes for ever" in {
      val timing = StepTiming(Some(90.seconds), Some(600.millis), firstPass = Some(Duration.Inf), total = None, totalReps = 3, insideLoop = true)
      Decoder.decodeMessage[StepTiming](Encoder.encode(timing).getBytes).value shouldBe timing
    }
  }
}
