package com.leagueplans.common.model

import com.leagueplans.common.JsonSpec
import io.circe.Json
import org.scalatest.Assertion

/** LeagueTaskTier's JSON encoding. LeagueTaskTierTest covers its binary one, whose spec can't share these helpers */
final class LeagueTaskTierJsonTest extends JsonSpec {
  "LeagueTaskTier" - {
    "encoding values to and decoding values from an expected encoding" - {
      def test(tier: LeagueTaskTier, expected: String): Assertion =
        testRoundTripSerialisation(tier, Json.fromString(expected))

      "Beginner" in test(LeagueTaskTier.Beginner, "Beginner")
      "Easy" in test(LeagueTaskTier.Easy, "Easy")
      "Medium" in test(LeagueTaskTier.Medium, "Medium")
      "Hard" in test(LeagueTaskTier.Hard, "Hard")
      "Elite" in test(LeagueTaskTier.Elite, "Elite")
      "Master" in test(LeagueTaskTier.Master, "Master")
    }

    "refuses an unknown tier" in {
      Json.fromString("Grandmaster").as[LeagueTaskTier].isLeft shouldBe true
    }
  }
}
