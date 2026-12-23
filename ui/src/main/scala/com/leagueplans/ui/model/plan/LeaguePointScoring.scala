package com.leagueplans.ui.model.plan

import com.leagueplans.codec.decoding.Decoder
import com.leagueplans.codec.encoding.Encoder
import com.leagueplans.common.model.{LeagueTask, LeagueTaskTier}
import com.leagueplans.ui.model.player.mode.Mode

object LeaguePointScoring {
  given Encoder[LeaguePointScoring] = Encoder.derived
  given Decoder[LeaguePointScoring] = Decoder.derived
}

final case class LeaguePointScoring(
  league: Mode.League,
  tiers: Map[LeagueTaskTier, Int]
) {
  def apply(task: LeagueTask): Int =
    league.tierOf(task).flatMap(tiers.get).getOrElse(0)
}
