package com.leagueplans.ui.dom.planning.player.stats

import com.leagueplans.common.model.Skill
import com.leagueplans.common.model.Skill.*
import com.leagueplans.ui.model.player.league.LeagueStatus
import com.leagueplans.ui.model.player.skill.{Exp, Level, LevelProgress, Stats}
import com.leagueplans.ui.model.player.{GridStatus, Player}
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class SkillRowsTest extends AnyFreeSpec with Matchers {
  private def player(mining: Exp, unlocked: Set[Skill] = Set.empty): Player =
    Player(Stats(Mining -> mining), Map.empty, Set.empty, Set.empty, LeagueStatus(0, Set.empty, unlocked), GridStatus(Set.empty))

  /** One that differs between skills, and between players */
  private val multiplierOf: (Skill, Player) => Double =
    (skill, player) => if (skill == Mining && player.stats(Mining).raw > 0) 5 else 1

  private def state(exp: Exp, unlocked: Boolean = true): SkillRows.RowState =
    SkillRows.RowState(LevelProgress(exp, exp), exp, unlocked, multiplier = 1, previousMultiplier = 1)

  "SkillRows" - {
    "a row's state" - {
      "compares the player with the one before the focused step" in {
        val before = player(Exp(0))
        SkillRows.rowState(Mining, player(Exp(100), unlocked = Set(Mining)), Some(before), multiplierOf) shouldBe
          SkillRows.RowState(LevelProgress(Exp(100), Exp(0)), Exp(100), unlocked = true, multiplier = 5, previousMultiplier = 1)
      }

      "shows no change when no step is focused" in {
        SkillRows.rowState(Mining, player(Exp(100)), None, multiplierOf) shouldBe
          SkillRows.RowState(LevelProgress(Exp(100), Exp(100)), Exp(100), unlocked = false, multiplier = 5, previousMultiplier = 5)
      }
    }

    "what the focused step added" - {
      def gain(exp: Exp, was: Exp): Option[String] =
        SkillRows.gain(LevelProgress(exp, was))

      "is the exp, with any levels gained" in {
        gain(Exp(20), Exp(0)) shouldBe Some("+20")
        gain(Level(2).bound, Exp(0)) shouldBe Some("+83 · 1 level")
        gain(Level(3).bound, Exp(0)) shouldBe Some("+174 · 2 levels")
      }

      "is left out when nothing was gained" in {
        gain(Exp(100), Exp(100)) shouldBe None
      }
    }

    "a row's tooltip" - {
      "gives the exact exp, and rounds the progress down so that it never reads as 100%" in {
        SkillRows.describe(state(Level(41).bound - Exp(1)), Mining) shouldBe
          "Mining: 41,170 xp · 99% of the way to level 41"
      }

      "leaves out the progress at level 99" in {
        SkillRows.describe(state(Exp.max), Mining) shouldBe "Mining: 200,000,000 xp"
      }

      "says when the skill is locked" in {
        SkillRows.describe(state(Exp(0), unlocked = false), Mining) shouldBe
          "Mining: 0 xp · 0% of the way to level 2 · locked"
      }
    }

    "the skills go down each column of the stats panel in turn" in {
      SkillRows.columnOrder shouldBe List(
        Attack, Strength, Defence, Ranged, Prayer, Magic, Runecraft, Construction,
        Hitpoints, Agility, Herblore, Thieving, Crafting, Fletching, Slayer, Hunter,
        Mining, Smithing, Fishing, Cooking, Firemaking, Woodcutting, Farming, Sailing
      )
    }

    "a multiplier has no trailing zeros" in {
      List(1.0 -> "1", 20.0 -> "20", 7.5 -> "7.5", 1.25 -> "1.25").foreach((multiplier, text) =>
        SkillRows.formatMultiplier(multiplier) shouldBe text
      )
    }

    "a bar's width is a percentage" in {
      SkillRows.percent(0) shouldBe "0.0%"
      SkillRows.percent(0.1234) shouldBe "12.3%"
      SkillRows.percent(1) shouldBe "100.0%"
    }
  }
}
