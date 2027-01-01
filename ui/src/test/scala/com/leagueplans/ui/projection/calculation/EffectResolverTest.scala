package com.leagueplans.ui.projection.calculation

import com.leagueplans.common.model.{LeagueTask, LeagueTaskTier, Skill}
import com.leagueplans.ui.model.plan.{Effect, EffectList, ExpMultiplier, ExpTarget, Step}
import com.leagueplans.ui.model.player.league.LeagueStatus
import com.leagueplans.ui.model.player.shop.Purchases
import com.leagueplans.ui.model.player.skill.{Exp, Level, Stats}
import com.leagueplans.ui.model.player.{Cache, GridStatus, Player}
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class EffectResolverTest extends AnyFreeSpec with Matchers {
  private val cache = Cache(Set.empty, Set.empty, Set.empty, Set.empty, Set.empty)
  private val player = Player(Stats(), Map.empty, Set.empty, Set.empty, LeagueStatus(0, Set.empty, Set.empty), GridStatus(Set.empty))

  private def resolver(multiplier: Double): EffectResolver =
    EffectResolver(
      List(ExpMultiplier(Skill.values.toSet, ExpMultiplier.Kind.Multiplicative, multiplier, List.empty)),
      _ => 0,
      cache,
      Purchases.none
    )

  "EffectResolver" - {
    "gaining exp" - {
      "applies the multiplier" in {
        resolver(5).resolve(player, Effect.GainExp(Skill.Attack, 1, Exp(10))).stats(Skill.Attack) shouldBe Exp(50)
      }

      "stops at 200M exp, as the game does" in {
        resolver(1).resolve(player, Effect.GainExp(Skill.Attack, 1, Exp(150000000)), Effect.GainExp(Skill.Attack, 1, Exp(150000000)))
          .stats(Skill.Attack) shouldBe Exp.max
      }

      "doesn't wrap round when the actions come to more exp than an Int holds" in {
        resolver(1).resolve(player, Effect.GainExp(Skill.Attack, 2, Exp(150000000))).stats(Skill.Attack) shouldBe Exp.max
      }

      "doesn't wrap round when the exp after the multiplier passes what an Int holds" in {
        resolver(16).resolve(player, Effect.GainExp(Skill.Attack, 1, Exp(150000000)), Effect.GainExp(Skill.Attack, 1, Exp(150000000)))
          .stats(Skill.Attack) shouldBe Exp.max
      }
    }

    "gaining exp until a target" - {
      def toLevel(level: Int, each: Option[Exp]) = Effect.GainExpToTarget(Skill.Attack, ExpTarget.AtLevel(Level(level)), each)

      "takes the actions that reach it, from the exp where it applies" in {
        // Level 10 is 1,154 xp: 24 actions of 10 xp at 5× from nothing, but 23 from 50 xp
        resolver(5).resolve(player, toLevel(10, Some(Exp(10)))).stats(Skill.Attack) shouldBe Exp(1200)
        resolver(5).resolve(player, Effect.GainExp(Skill.Attack, 1, Exp(10)), toLevel(10, Some(Exp(10))))
          .stats(Skill.Attack) shouldBe Exp(1200)
      }

      "gains the least that reaches it with no exp each" in {
        resolver(5).resolve(player, toLevel(10, None)).stats(Skill.Attack) shouldBe Exp(1154)
        // 27.7 base xp, as 27.6 comes to 82.8 at 3× and level 2 is 83
        resolver(3).resolve(player, toLevel(2, None)).stats(Skill.Attack) shouldBe Exp.tenths(831)
      }

      "stops at 200M exp, though the least that reaches it would pass it" in {
        val toMax = Effect.GainExpToTarget(Skill.Attack, ExpTarget.AtExp(Exp.max), None)
        resolver(3).resolve(player, toMax).stats(Skill.Attack) shouldBe Exp.max
      }

      "gains nothing once it's reached" in {
        val there = resolver(1).resolve(player, Effect.GainExp(Skill.Attack, 1, Exp(2000)))
        resolver(1).resolve(there, toLevel(10, Some(Exp(10)))) shouldBe there
      }
    }

    "completing a league task" - {
      val task = LeagueTask(1, "Task", "Do a task", leagues1Props = Some(LeagueTaskTier.Easy))
      val scored = EffectResolver(List.empty, _ => 10, cache.copy(leagueTasks = Map(task.id -> task)), Purchases.none)

      "gains its points, but only once" in {
        val once = scored.resolve(player, Effect.CompleteLeagueTask(task.id))
        once.leagueStatus shouldBe LeagueStatus(10, Set(task.id), Set.empty)
        scored.resolve(once, Effect.CompleteLeagueTask(task.id)) shouldBe once
      }
    }

    "playing a step" - {
      def step(effects: Effect*): Step = Step("Train").deepCopy(directEffects = EffectList(effects.toList))
      val gain = Effect.GainExp(Skill.Attack, 1, Exp(1000))
      val toLevel10 = Effect.GainExpToTarget(Skill.Attack, ExpTarget.AtLevel(Level(10)), None)

      "applies its effects in order" in {
        // Level 10 is 1,154 xp, so the target adds only 154 xp after the gain
        resolver(1).resolveStep(player, step(gain, toLevel10), reps = 1).stats(Skill.Attack) shouldBe Exp(1154)
        resolver(1).resolveStep(player, step(toLevel10, gain), reps = 1).stats(Skill.Attack) shouldBe Exp(2154)
      }

      "applies all of its effects in each repetition, before starting the next" in {
        // Only the first repetition's target adds anything. Applying the gain three times first
        // would come to 3,000 xp, with nothing left for the target to add.
        resolver(1).resolveStep(player, step(gain, toLevel10), reps = 3).stats(Skill.Attack) shouldBe Exp(3154)
      }

      "changes nothing with no repetitions" in {
        resolver(1).resolveStep(player, step(gain), reps = 0) shouldBe player
      }
    }

    "marks what's completed or unlocked" in {
      val done = resolver(1).resolve(
        player,
        Effect.CompleteQuest(1),
        Effect.CompleteDiaryTask(2),
        Effect.CompleteGridTile(3),
        Effect.CompleteGridTile(3),
        Effect.UnlockSkill(Skill.Fishing)
      )
      done.completedQuests shouldBe Set(1)
      done.completedDiaryTasks shouldBe Set(2)
      done.gridStatus shouldBe GridStatus(Set(3))
      done.leagueStatus.skillsUnlocked shouldBe Set(Skill.Fishing)
    }
  }
}
