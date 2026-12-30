package com.leagueplans.common.model

import com.leagueplans.common.JsonSpec
import io.circe.Json
import org.scalatest.Assertion

final class LeagueTaskAreaTest extends JsonSpec {
  "LeagueTaskArea" - {
    "encoding values to and decoding values from an expected encoding" - {
      def test(area: LeagueTaskArea, expected: String): Assertion =
        testRoundTripSerialisation(area, Json.fromString(expected))

      "Global" in test(LeagueTaskArea.Global, "Global")
      "Misthalin" in test(LeagueTaskArea.Misthalin, "Misthalin")
      "Karamja" in test(LeagueTaskArea.Karamja, "Karamja")
      "Asgarnia" in test(LeagueTaskArea.Asgarnia, "Asgarnia")
      "Fremennik" in test(LeagueTaskArea.Fremennik, "Fremennik Provinces")
      "Kandarin" in test(LeagueTaskArea.Kandarin, "Kandarin")
      "Desert" in test(LeagueTaskArea.Desert, "Kharidian Desert")
      "Kourend" in test(LeagueTaskArea.Kourend, "Kourend & Kebos")
      "Morytania" in test(LeagueTaskArea.Morytania, "Morytania")
      "Tirannwn" in test(LeagueTaskArea.Tirannwn, "Tirannwn")
      "Varlamore" in test(LeagueTaskArea.Varlamore, "Varlamore")
      "Wilderness" in test(LeagueTaskArea.Wilderness, "Wilderness")
    }

    "refuses an unknown area" in {
      Json.fromString("Zeah").as[LeagueTaskArea].isLeft shouldBe true
    }
  }
}
