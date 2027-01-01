package com.leagueplans.ui.model.player.mode

import com.leagueplans.codec.decoding.{Decoder, DecodingFailure}
import com.leagueplans.codec.encoding.Encoder
import com.leagueplans.common.model.{LeagueTask, LeagueTaskArea, LeagueTaskTier, ShopMode, ShopRefresh}
import com.leagueplans.ui.model.plan.Plan

trait Mode {
  def name: String

  /** What the mode is called in saved plans, so it must never change */
  def key: String

  def settings: Plan.Settings.Explicit
  /** What fills a shop's stock again */
  def shopRefresh: ShopRefresh
  /** What the mode is called where a shop's stock is limited to it */
  def shopMode: Option[ShopMode]
}

object Mode {
  /** Each league says where its own tasks' details are, so that one can't be added without them */
  trait League extends Mode {
    /** The task's tier, or None if it isn't in this league */
    def tierOf(task: LeagueTask): Option[LeagueTaskTier]

    /** The task's area, or None if it isn't in this league, or the league's tasks have no areas */
    def areaOf(task: LeagueTask): Option[LeagueTaskArea]
  }

  object League {
    val all: List[League] =
      List(LeaguesI, LeaguesII, LeaguesIII, LeaguesIV, LeaguesV, LeaguesVI)

    given Encoder[League] = encoder
    given Decoder[League] = decoder("league", all)
  }

  /** Only some shops restocked when they were opened again, but which ones isn't documented, so all
    * are taken to */
  trait Deadman extends Mode {
    val shopRefresh: ShopRefresh = ShopRefresh.Reopen
    val shopMode: Option[ShopMode] = Some(ShopMode.Deadman)
  }

  object Deadman {
    val all: List[Deadman] =
      List(Armageddon, Annihilation)
  }

  val all: List[Mode] =
    ((MainGame +: League.all) :+ GridMaster) ++ Deadman.all

  given Encoder[Mode] = encoder
  given Decoder[Mode] = decoder("mode", all)

  private def encoder[M <: Mode]: Encoder[M] =
    Encoder[String].contramap(_.key)

  private def decoder[M <: Mode](kind: String, modes: List[M]): Decoder[M] =
    Decoder[String].emap(key =>
      modes.find(_.key == key).toRight(DecodingFailure(s"Could not decode unexpected $kind: [$key]"))
    )
}
