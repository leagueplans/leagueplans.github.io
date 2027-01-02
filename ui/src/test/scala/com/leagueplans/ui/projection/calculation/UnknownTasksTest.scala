package com.leagueplans.ui.projection.calculation

import com.leagueplans.common.model.{GridTile, LeagueTask, LeagueTaskTier, Skill}
import com.leagueplans.ui.model.common.forest.Forest
import com.leagueplans.ui.model.plan.*
import com.leagueplans.ui.model.plan.Effect.*
import com.leagueplans.ui.model.player.diary.{DiaryRegion, DiaryTask, DiaryTier}
import com.leagueplans.ui.model.player.league.LeagueStatus
import com.leagueplans.ui.model.player.mode.{GridMaster, LeaguesI, Mode}
import com.leagueplans.ui.model.player.skill.{Exp, Stats}
import com.leagueplans.ui.model.player.{Cache, GridStatus, Player, Quest, UnknownTask}
import com.leagueplans.ui.projection.model.StepError
import org.scalajs.dom.AbortController
import org.scalajs.macrotaskexecutor.MacrotaskExecutor
import org.scalatest.freespec.AsyncFreeSpec
import org.scalatest.matchers.should.Matchers

import scala.concurrent.{ExecutionContext, Future}

/** What becomes of a plan that completes quests, tasks, and tiles the data doesn't have */
final class UnknownTasksTest extends AsyncFreeSpec with Matchers {
  override implicit val executionContext: ExecutionContext = MacrotaskExecutor.Implicits.global

  private val cache = Cache(
    Set.empty,
    Set(Quest(1, "Cook's Assistant", points = 1)),
    Set(DiaryTask(1, DiaryRegion.Ardougne, DiaryTier.Easy, "Pick a flower")),
    Set(LeagueTask(1, "Task", "Do a task", leagues1Props = Some(LeagueTaskTier.Easy))),
    Set(GridTile(1, "Fill a tile", row = 0, column = 0))
  )
  private val resolver = EffectResolver(Plan.Settings.Deferred(LeaguesI), cache)
  private val player =
    Player(Stats(), Map.empty, Set.empty, Set.empty, LeagueStatus(0, Set.empty, Skill.values.toSet), GridStatus(Set.empty))

  private def step(effects: Effect*): Step =
    Step(Step.ID.fromString("step"), StepDetails("step").copy(directEffects = EffectList(effects.toList)))

  private def errors(mode: Mode, step: Step): Future[List[StepError]] =
    new StepErrorFinder(Plan.Settings.Deferred(mode), player, resolver, cache)
      .findAsync(Forest.from(Map(step.id -> step), Map.empty, List(step.id)), new AbortController().signal)
      .map(_.get.errors.getOrElse(step.id, List.empty))

  private def replay(effects: Effect*): Player =
    effects.foldLeft(player)(resolver.resolve)

  private val kinds: List[(String, Mode, Int => Effect, Player => Set[Int])] = List(
    ("quest", LeaguesI, CompleteQuest(_), _.completedQuests),
    ("diary task", LeaguesI, CompleteDiaryTask(_), _.completedDiaryTasks),
    ("league task", LeaguesI, CompleteLeagueTask(_), _.leagueStatus.completedTasks),
    ("grid tile", GridMaster, CompleteGridTile(_), _.gridStatus.completedTiles)
  )

  "An unknown" - kinds.foreach { (kind, mode, complete, completed) =>
    val problem = s"This plan uses a $kind that this version of the planner doesn't know"

    kind - {
      "counts as completed, and the rest of the plan is still worked out" in {
        val after = replay(complete(99), GainExp(Skill.Fishing, 1, Exp(10)), complete(1))
        completed(after) shouldBe Set(99, 1)
        after.stats(Skill.Fishing) should not be player.stats(Skill.Fishing)
      }

      "is the only problem with completing it, and leaves the rest alone" in {
        errors(mode, step(complete(1), complete(99))).map(_ shouldBe List(
          StepError(StepError.Source.Effect(1, complete(99)), problem)
        ))
      }

      "is a problem once for a step that repeats" in {
        errors(mode, step(complete(99)).deepCopy(repetitions = Repetitions.Fixed(3))).map(_.map(_.message) shouldBe List(problem))
      }

      "still can't be completed twice" in {
        errors(mode, step(complete(99), complete(99))).map(_.map(_.message) shouldBe List(
          problem,
          problem,
          s"${if (kind == "quest") s"Unknown $kind #99" else s"\"Unknown $kind #99\""} has already been completed"
        ))
      }
    }
  }

  "Unknown quests and tasks" - {
    "give no points" in {
      replay(CompleteLeagueTask(99)).leagueStatus.leaguePoints shouldBe 0
      replay(CompleteLeagueTask(1)).leagueStatus.leaguePoints should be > 0
      cache.quests(99).points shouldBe 0
    }

    "are never listed" in {
      List(cache.quests(99), cache.diaryTasks(99), cache.leagueTasks(99), cache.gridTiles(99)) shouldBe
        List(UnknownTask.quest(99), UnknownTask.diaryTask(99), UnknownTask.leagueTask(99), UnknownTask.gridTile(99))
      List(cache.quests, cache.diaryTasks, cache.leagueTasks, cache.gridTiles).map(_.keySet) shouldBe List.fill(4)(Set(1))
      cache.quests.values.map(_.id).toList shouldBe List(1)
    }
  }
}
