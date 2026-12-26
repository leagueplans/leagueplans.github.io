package com.leagueplans.ui.model.player.diary

import com.leagueplans.common.JsonSpec
import io.circe.Json
import io.circe.syntax.EncoderOps

final class DiaryTaskTest extends JsonSpec {
  "DiaryTask" - {
    "encoding values to and decoding values from an expected encoding" in {
      val (region, tier) = (DiaryRegion.Lumbridge, DiaryTier.Hard)
      testRoundTripSerialisation(
        DiaryTask(75, region, tier, "Cast Bones to Peaches in Al Kharid palace."),
        Json.obj(
          "id" -> Json.fromInt(75),
          "region" -> region.asJson,
          "tier" -> tier.asJson,
          "description" -> Json.fromString("Cast Bones to Peaches in Al Kharid palace.")
        )
      )
    }
  }
}
