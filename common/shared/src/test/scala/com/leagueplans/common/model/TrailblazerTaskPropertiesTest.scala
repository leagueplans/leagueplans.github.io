package com.leagueplans.common.model

import com.leagueplans.common.JsonSpec
import io.circe.Json
import io.circe.syntax.EncoderOps

final class TrailblazerTaskPropertiesTest extends JsonSpec {
  "TrailblazerTaskProperties" - {
    "encoding values to and decoding values from an expected encoding" in {
      val (tier, area) = (LeagueTaskTier.Hard, LeagueTaskArea.Desert)
      testRoundTripSerialisation(
        TrailblazerTaskProperties(tier, area),
        Json.obj("tier" -> tier.asJson, "area" -> area.asJson)
      )
    }
  }
}
