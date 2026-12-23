package com.leagueplans.ui.model.plan

import com.leagueplans.codec.codecs.CodecSpec
import com.leagueplans.codec.decoding.Decoder
import com.leagueplans.codec.encoding.Encoder
import com.leagueplans.common.model.{LeagueTask, LeagueTaskArea, LeagueTaskTier, ShatteredRelicsTaskProperties, TrailblazerTaskProperties}
import com.leagueplans.ui.model.player.mode.{LeaguesII, Mode}

final class LeaguePointScoringTest extends CodecSpec {
  "LeaguePointScoring" - {
    "encoding values to and decoding values from an expected encoding" in {
      val tier1 = LeagueTaskTier.Easy
      val tier1Qnt = 5

      val tier2 = LeagueTaskTier.Medium
      val tier2Qnt = 20

      testRoundTripSerialisation(
        LeaguePointScoring(
          LeaguesII,
          Map(tier1 -> tier1Qnt, tier2 -> tier2Qnt)
        ),
        Decoder.decodeMessage,
        Array[Byte](0b11, 0b1001) ++ Encoder.encode[Mode.League](LeaguesII).getBytes ++
          Array[Byte](0b1100, 0b1000, 0b100, 0b100) ++ Encoder.encode(tier1).getBytes ++
          Array[Byte](0b1000) ++ Encoder.encode(tier1Qnt).getBytes ++
          Array[Byte](0b1100, 0b1000, 0b100, 0b100) ++ Encoder.encode(tier2).getBytes ++
          Array[Byte](0b1000) ++ Encoder.encode(tier2Qnt).getBytes
      )
    }

    "scores a task by its tier in the league, and nothing if it isn't in it" in {
      import LeagueTaskArea.Global
      val tiers = LeagueTaskTier.values.toList
      val scoring = LeaguePointScoring(_, tiers.map(tier => tier -> (tier.ordinal + 1) * 10).toMap)
      val task = LeagueTask(
        1, "Task", "Do a task",
        Some(LeagueTaskTier.Easy),
        Some(TrailblazerTaskProperties(LeagueTaskTier.Medium, Global)),
        Some(ShatteredRelicsTaskProperties(LeagueTaskTier.Beginner, ShatteredRelicsTaskProperties.Category.Quest)),
        Some(TrailblazerTaskProperties(LeagueTaskTier.Hard, Global)),
        Some(TrailblazerTaskProperties(LeagueTaskTier.Elite, Global)),
        Some(TrailblazerTaskProperties(LeagueTaskTier.Master, Global))
      )
      Mode.League.all.map(scoring(_)(task)) shouldEqual List(20, 30, 10, 40, 50, 60)

      val inNone = LeagueTask(2, "Task", "Do a task")
      Mode.League.all.map(scoring(_)(inNone)).distinct shouldEqual List(0)
      // A tier that the league gives no points for
      LeaguePointScoring(LeaguesII, Map.empty)(task) shouldEqual 0
    }
  }
}
