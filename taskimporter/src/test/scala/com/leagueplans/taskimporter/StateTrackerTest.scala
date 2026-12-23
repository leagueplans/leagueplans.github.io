package com.leagueplans.taskimporter

import com.leagueplans.common.model.LeagueTask
import com.leagueplans.taskimporter.DecisionMaker.Decision
import com.leagueplans.taskimporter.StateTracker.State
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class StateTrackerTest extends AnyFreeSpec with Matchers {
  private def task(id: Int, name: String): LeagueTask =
    LeagueTask(id, name, description = s"$name.")

  private val goblin = task(id = 4, "Defeat a Goblin")
  private val cow = task(id = 9, "Defeat a Cow")
  // A scraped list numbers its tasks from 1, whatever IDs the existing tasks have
  private val scrapedGoblin = task(id = 1, "Kill a Goblin")
  private val scrapedChicken = task(id = 2, "Kill a Chicken")

  private val initial = State.initial(List(goblin, cow), List(scrapedGoblin, scrapedChicken))

  "StateTracker" - {
    "merging a task keeps the existing ID, and leaves the other tasks to be dealt with" in {
      val merged = goblin.copy(name = scrapedGoblin.name)
      val state = initial.handle(Decision.Merge(goblin, scrapedGoblin, merged))

      state.processedTasks shouldBe List(merged)
      state.remainingExistingTasks.values.toList shouldBe List(cow)
      state.remainingNewTasks.values.toList shouldBe List(scrapedChicken)
    }

    "new tasks get the IDs after the highest existing one" in {
      val state = initial.handle(Decision.New(scrapedGoblin)).handle(Decision.New(scrapedChicken))

      state.processedTasks shouldBe List(scrapedGoblin.copy(id = 10), scrapedChicken.copy(id = 11))
      state.remainingExistingTasks.values.toList shouldBe List(goblin, cow)
      state.remainingNewTasks shouldBe empty
    }

    "a decision given twice counts once" - {
      "for a new task" in {
        val once = initial.handle(Decision.New(scrapedChicken))
        once.handle(Decision.New(scrapedChicken)) shouldBe once
      }

      "for a merge" in {
        val merge = Decision.Merge(goblin, scrapedGoblin, goblin)
        val once = initial.handle(merge)
        once.handle(merge) shouldBe once
      }
    }
  }
}
