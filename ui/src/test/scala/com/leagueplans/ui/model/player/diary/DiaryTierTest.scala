package com.leagueplans.ui.model.player.diary

import com.leagueplans.common.JsonSpec
import io.circe.Json
import org.scalatest.Assertion

final class DiaryTierTest extends JsonSpec {
  "DiaryTier" - {
    "encoding values to and decoding values from an expected encoding" - {
      def test(tier: DiaryTier, expected: String): Assertion =
        testRoundTripSerialisation(tier, Json.fromString(expected))

      "Easy" in test(DiaryTier.Easy, "Easy")
      "Medium" in test(DiaryTier.Medium, "Medium")
      "Hard" in test(DiaryTier.Hard, "Hard")
      "Elite" in test(DiaryTier.Elite, "Elite")
    }

    "refuses an unknown tier" in {
      Json.fromString("Master").as[DiaryTier].isLeft shouldBe true
    }
  }
}
