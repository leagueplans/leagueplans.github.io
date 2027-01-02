package com.leagueplans.ui.model.plan

import com.leagueplans.codec.decoding.Decoder
import com.leagueplans.codec.encoding.Encoder
import com.leagueplans.common.model.{ShopMode, ShopRefresh}
import com.leagueplans.ui.model.common.forest.Forest
import com.leagueplans.ui.model.player.Player
import com.leagueplans.ui.model.player.mode.Mode

object Plan {
  given Encoder[Plan] = Encoder.derived
  given Decoder[Plan] = Decoder.derived
  
  sealed trait Settings {
    def initialPlayer: Player
    def expMultipliers: List[ExpMultiplier]
    def maybeLeaguePointScoring: Option[LeaguePointScoring]
    def shopRefresh: ShopRefresh
    /** What the game mode is called where a shop's stock is limited to it */
    def shopMode: Option[ShopMode]
  }
  
  object Settings {
    final case class Deferred(mode: Mode) extends Settings {
      val initialPlayer: Player =
        mode.settings.initialPlayer
        
      val expMultipliers: List[ExpMultiplier] =
        mode.settings.expMultipliers
        
      val maybeLeaguePointScoring: Option[LeaguePointScoring] = 
        mode.settings.maybeLeaguePointScoring

      val shopRefresh: ShopRefresh =
        mode.shopRefresh

      val shopMode: Option[ShopMode] =
        mode.shopMode
    }
    
    final case class Explicit(
      initialPlayer: Player,
      expMultipliers: List[ExpMultiplier],
      maybeLeaguePointScoring: Option[LeaguePointScoring]
    ) extends Settings {
      // These aren't saved, as plans with settings of their own don't have a game mode to follow
      def shopRefresh: ShopRefresh = ShopRefresh.World
      def shopMode: Option[ShopMode] = None
    }
    
    given Encoder[Settings] = Encoder.derived
    given Decoder[Settings] = Decoder.derived
  }
}

/** @param completion can hold steps that aren't in the plan, as undoing a deletion brings them back */
final case class Plan(
  name: String,
  steps: Forest[Step.ID, Step],
  settings: Plan.Settings,
  completion: Completion
)
