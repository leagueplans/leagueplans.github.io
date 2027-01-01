package com.leagueplans.ui.model.player.mode

import com.leagueplans.common.model.{LeagueTask, LeagueTaskArea, LeagueTaskTier, ShopMode, ShopRefresh, Skill}
import com.leagueplans.common.model.Skill.{Agility, Herblore, Hitpoints}
import com.leagueplans.ui.model.plan.{ExpMultiplier, LeaguePointScoring, Plan}
import com.leagueplans.ui.model.player.skill.{Level, Stats}

object LeaguesI extends Mode.League {
  val name: String = "Twisted League"
  val key: String = "leagues-1"
  val shopRefresh: ShopRefresh = ShopRefresh.World
  val shopMode: Option[ShopMode] = Some(ShopMode.TwistedLeague)

  def tierOf(task: LeagueTask): Option[LeagueTaskTier] =
    task.leagues1Props

  def areaOf(task: LeagueTask): Option[LeagueTaskArea] =
    None

  val settings: Plan.Settings.Explicit =
    Plan.Settings.Explicit(
      initialPlayer = MainGame.initialPlayer.copy(
        stats = Stats(
          Agility -> Level(15).bound,
          Herblore -> Level(3).bound,
          Hitpoints -> Level(10).bound
        ),
        completedQuests = Set(
          17, // Dragon Slayer
          18, // Druidic Ritual
          53, // Rune Mysteries
          130, // Eagle's Peak
          202 // Learning the Ropes
        ),
        completedDiaryTasks = Set(
          256, // Travel to the fairy ring south of Mount Karuulm
          278 // Cast Monster Examine on a mountain troll south of Mount Quidamortem
        )
      ),
      expMultipliers = List(ExpMultiplier(
        Skill.values.toSet,
        ExpMultiplier.Kind.Multiplicative,
        base = 5,
        thresholds = List.empty
      )),
      maybeLeaguePointScoring = Some(LeaguePointScoring(
        LeaguesI,
        Map(
          LeagueTaskTier.Easy -> 10,
          LeagueTaskTier.Medium -> 50,
          LeagueTaskTier.Hard -> 100,
          LeagueTaskTier.Elite -> 250,
          LeagueTaskTier.Master -> 500
        )
      ))
    )
}
