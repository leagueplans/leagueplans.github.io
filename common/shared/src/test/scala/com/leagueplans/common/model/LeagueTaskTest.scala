package com.leagueplans.common.model

import com.leagueplans.common.JsonSpec
import io.circe.Json
import io.circe.syntax.EncoderOps

final class LeagueTaskTest extends JsonSpec {
  "LeagueTask" - {
    "encoding values to and decoding values from an expected encoding" in {
      val tier = LeagueTaskTier.Easy
      val relics = ShatteredRelicsTaskProperties(tier, ShatteredRelicsTaskProperties.Category.Quest)
      def inArea(area: LeagueTaskArea) = TrailblazerTaskProperties(tier, area)
      val (two, four, five, six) =
        (inArea(LeagueTaskArea.Global), inArea(LeagueTaskArea.Kourend), inArea(LeagueTaskArea.Desert), inArea(LeagueTaskArea.Karamja))

      testRoundTripSerialisation(
        LeagueTask(1, "Client of Kourend", "Complete the quest.", Some(tier), Some(two), Some(relics), Some(four), Some(five), Some(six)),
        Json.obj(
          "id" -> Json.fromInt(1),
          "name" -> Json.fromString("Client of Kourend"),
          "description" -> Json.fromString("Complete the quest."),
          "leagues1Props" -> tier.asJson,
          "leagues2Props" -> two.asJson,
          "leagues3Props" -> relics.asJson,
          "leagues4Props" -> four.asJson,
          "leagues5Props" -> five.asJson,
          "leagues6Props" -> six.asJson
        )
      )
    }
  }
}
