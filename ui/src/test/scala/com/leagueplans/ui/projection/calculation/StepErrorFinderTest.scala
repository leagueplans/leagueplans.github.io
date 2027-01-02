package com.leagueplans.ui.projection.calculation

import com.leagueplans.common.model.{GridTile, LeagueTask, LeagueTaskTier, Skill}
import com.leagueplans.ui.model.common.forest.Forest
import com.leagueplans.ui.model.plan.*
import com.leagueplans.ui.model.player.diary.{DiaryRegion, DiaryTask, DiaryTier}
import com.leagueplans.ui.model.player.league.LeagueStatus
import com.leagueplans.ui.model.player.mode.{LeaguesI, MainGame, Mode}
import com.leagueplans.ui.model.player.skill.{Level, Stats}
import com.leagueplans.ui.model.player.{Cache, GridStatus, Player, Quest}
import com.leagueplans.ui.projection.model.StepError
import com.leagueplans.ui.model.player.shop.Purchases
import org.scalajs.dom.AbortController
import org.scalajs.macrotaskexecutor.MacrotaskExecutor
import org.scalatest.freespec.AsyncFreeSpec
import org.scalatest.matchers.should.Matchers

import scala.concurrent.{ExecutionContext, Future}

final class StepErrorFinderTest extends AsyncFreeSpec with Matchers {
  override implicit val executionContext: ExecutionContext = MacrotaskExecutor.Implicits.global

  private val quest = Quest(1, "Cook's Assistant", points = 1)
  private val diaryTask = DiaryTask(1, DiaryRegion.Ardougne, DiaryTier.Easy, "Pick a flower")
  private val leagueTask = LeagueTask(1, "Task", "Do a task", leagues1Props = Some(LeagueTaskTier.Easy))
  private val gridTile = GridTile(1, "Fill a tile", row = 0, column = 0)
  private val cache = Cache(Set.empty, Set(quest), Set(diaryTask), Set(leagueTask), Set(gridTile))
  private val resolver = EffectResolver(List.empty, _ => 0, cache, Purchases.none)
  private val player = Player(Stats(), Map.empty, Set.empty, Set.empty, LeagueStatus(0, Set.empty, Skill.values.toSet), GridStatus(Set.empty))

  private def step(id: String, reps: Int, effects: Effect*): Step =
    Step(
      Step.ID.fromString(id),
      StepDetails(id).copy(directEffects = EffectList(effects.toList), repetitions = Repetitions.Fixed(reps))
    )

  private def completeQuest(id: String, reps: Int, times: Int = 1): Step =
    step(id, reps, List.fill(times)(Effect.CompleteQuest(quest.id))*)

  private def errors(mode: Mode, steps: Step*): Future[Map[Step.ID, List[StepError]]] =
    new StepErrorFinder(Plan.Settings.Deferred(mode), player, resolver, cache)
      .findAsync(
        Forest.from(steps.map(s => s.id -> s).toMap, Map.empty, steps.map(_.id).toList),
        new AbortController().signal
      )
      .map(_.get.errors)

  private def errorMessages(steps: Step*): Future[Map[Step.ID, List[String]]] =
    errors(MainGame, steps*).map(_.view.mapValues(_.map(_.message)).toMap)

  "StepErrorFinder" - {
    "completing a quest" - {
      "isn't a problem when the step that completes it repeats" in {
        errorMessages(completeQuest("a", reps = 3)).map(_ shouldBe Map.empty)
      }

      "is a problem when an earlier step has completed it" in {
        val later = completeQuest("b", reps = 1)
        errorMessages(completeQuest("a", reps = 3), later).map(
          _ shouldBe Map(later.id -> List("Cook's Assistant has already been completed"))
        )
      }

      "is a problem when the same step has already completed it" in {
        val step = completeQuest("a", reps = 1, times = 2)
        errorMessages(step).map(_ shouldBe Map(step.id -> List("Cook's Assistant has already been completed")))
      }
    }

    "in a step that runs more than once" - {
      "says which time, when its parent is what repeats" in {
        val first = completeQuest("a", reps = 1)
        val parent = step("parent", reps = 3)
        val child = completeQuest("child", reps = 1)
        val forest = Forest.from(
          List(first, parent, child).map(s => s.id -> s).toMap,
          Map(parent.id -> List(child.id)),
          List(first.id, parent.id)
        )
        new StepErrorFinder(Plan.Settings.Deferred(MainGame), player, resolver, cache)
          .findAsync(forest, new AbortController().signal)
          .map(_.get.errors(child.id).map(_.message) shouldBe List("1st time: Cook's Assistant has already been completed"))
      }

      "says which time, when it has substeps" in {
        val first = completeQuest("a", reps = 1)
        val parent = completeQuest("parent", reps = 3)
        val child = step("child", reps = 1)
        val forest = Forest.from(
          List(first, parent, child).map(s => s.id -> s).toMap,
          Map(parent.id -> List(child.id)),
          List(first.id, parent.id)
        )
        new StepErrorFinder(Plan.Settings.Deferred(MainGame), player, resolver, cache)
          .findAsync(forest, new AbortController().signal)
          .map(_.get.errors(parent.id).map(_.message) shouldBe List("1st time: Cook's Assistant has already been completed"))
      }
    }

    "completing a task or tile" - {
      val completions = List(
        "diary task" -> Effect.CompleteDiaryTask(diaryTask.id),
        "league task" -> Effect.CompleteLeagueTask(leagueTask.id),
        "grid tile" -> Effect.CompleteGridTile(gridTile.id)
      )

      completions.foreach((name, effect) =>
        s"isn't a problem when the step that completes a $name repeats, but is in a later step" in {
          val later = step("b", reps = 1, effect)
          errors(LeaguesI, step("a", reps = 3, effect), later).map(_.keySet shouldBe Set(later.id))
        }
      )
    }

    "checks league tasks against the plan's league" in {
      val task = step("a", reps = 1, Effect.CompleteLeagueTask(leagueTask.id))
      for {
        inLeague <- errors(LeaguesI, task)
        inMainGame <- errors(MainGame, task)
      } yield (inLeague.keySet, inMainGame.keySet) shouldBe (Set.empty, Set(task.id))
    }

    "says which of a step's requirements and effects each problem lies with" in {
      val met = Requirement.SkillLevel(Skill.Fishing, Level(1))
      val unmet = Requirement.SkillLevel(Skill.Fishing, Level(50))
      val completion = Effect.CompleteQuest(quest.id)
      val both = completeQuest("a", reps = 1, times = 2).deepCopy(requirements = List(met, unmet))
      errors(MainGame, both).map(
        _.view.mapValues(_.map(_.source)).toMap shouldBe
          Map(both.id -> List(StepError.Source.Requirement(1, unmet), StepError.Source.Effect(1, completion)))
      )
    }
  }
}
