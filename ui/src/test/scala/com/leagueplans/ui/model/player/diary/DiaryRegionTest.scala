package com.leagueplans.ui.model.player.diary

import com.leagueplans.common.JsonSpec
import io.circe.Json
import org.scalatest.Assertion

final class DiaryRegionTest extends JsonSpec {
  "DiaryRegion" - {
    "encoding values to and decoding values from an expected encoding" - {
      def test(region: DiaryRegion, expected: String): Assertion =
        testRoundTripSerialisation(region, Json.fromString(expected))

      "Ardougne" in test(DiaryRegion.Ardougne, "Ardougne")
      "Desert" in test(DiaryRegion.Desert, "Desert")
      "Falador" in test(DiaryRegion.Falador, "Falador")
      "Fremennik" in test(DiaryRegion.Fremennik, "Fremennik")
      "Kandarin" in test(DiaryRegion.Kandarin, "Kandarin")
      "Karamja" in test(DiaryRegion.Karamja, "Karamja")
      "Kourend" in test(DiaryRegion.Kourend, "Kourend")
      "Lumbridge" in test(DiaryRegion.Lumbridge, "Lumbridge")
      "Morytania" in test(DiaryRegion.Morytania, "Morytania")
      "Varrock" in test(DiaryRegion.Varrock, "Varrock")
      "WesternProvinces" in test(DiaryRegion.WesternProvinces, "WesternProvinces")
      "Wilderness" in test(DiaryRegion.Wilderness, "Wilderness")
    }

    "refuses an unknown region" in {
      Json.fromString("Zeah").as[DiaryRegion].isLeft shouldBe true
    }
  }
}
