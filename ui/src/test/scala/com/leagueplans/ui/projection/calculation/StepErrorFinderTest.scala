package com.leagueplans.ui.projection.calculation

import com.leagueplans.common.model.Skill
import com.leagueplans.ui.model.common.forest.Forest
import com.leagueplans.ui.model.plan.*
import com.leagueplans.ui.model.player.league.LeagueStatus
import com.leagueplans.ui.model.player.mode.MainGame
import com.leagueplans.ui.model.player.skill.Stats
import com.leagueplans.ui.model.player.{Cache, GridStatus, Player, Quest}
import org.scalajs.dom.AbortController
import org.scalajs.macrotaskexecutor.MacrotaskExecutor
import org.scalatest.freespec.AsyncFreeSpec
import org.scalatest.matchers.should.Matchers

import scala.concurrent.{ExecutionContext, Future}

final class StepErrorFinderTest extends AsyncFreeSpec with Matchers {
  override implicit val executionContext: ExecutionContext = MacrotaskExecutor.Implicits.global

  private val quest = Quest(1, "Cook's Assistant", points = 1)
  private val cache = Cache(Set.empty, Set(quest), Set.empty, Set.empty, Set.empty)
  private val resolver = EffectResolver(List.empty, _ => 0, cache)
  private val player = Player(Stats(), Map.empty, Set.empty, Set.empty, LeagueStatus(0, Set.empty, Skill.values.toSet), GridStatus(Set.empty))

  private def completeQuest(id: String, reps: Int, times: Int = 1): Step =
    Step(
      Step.ID.fromString(id),
      StepDetails(id).copy(
        directEffects = EffectList(List.fill(times)(Effect.CompleteQuest(quest.id))),
        repetitions = Repetitions.Fixed(reps)
      )
    )

  private def errorMessages(steps: Step*): Future[Map[Step.ID, List[String]]] =
    new StepErrorFinder(Plan.Settings.Deferred(MainGame), player, resolver, cache)
      .findAsync(
        Forest.from(steps.map(s => s.id -> s).toMap, Map.empty, steps.map(_.id).toList),
        new AbortController().signal
      )
      .map(_.get.errors.view.mapValues(_.map(_.message)).toMap)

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
  }
}
