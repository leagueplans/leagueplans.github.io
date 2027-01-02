package com.leagueplans.taskimporter

import com.leagueplans.common.model.{LeagueTask, LeagueTaskArea, LeagueTaskTier, TrailblazerTaskProperties}
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class TaskMergerTest extends AnyFreeSpec with Matchers {
  private val easy = TrailblazerTaskProperties(LeagueTaskTier.Easy, LeagueTaskArea.Global)
  private val hard = TrailblazerTaskProperties(LeagueTaskTier.Hard, LeagueTaskArea.Desert)

  private val existing = LeagueTask(
    id = 40,
    name = "Defeat a Goblin",
    description = "Defeat a Goblin.",
    leagues1Props = Some(LeagueTaskTier.Easy),
    leagues5Props = Some(easy)
  )

  "TaskMerger" - {
    "merging two tasks" - {
      val scraped = LeagueTask(
        id = 3,
        name = "Kill a goblin",
        description = "Kill one goblin.",
        leagues6Props = Some(hard)
      )

      "keeps the existing ID and other leagues' details, and adds the new league's" in {
        TaskMerger.mergePrioExisting(existing, scraped) shouldBe
          existing.copy(leagues6Props = Some(hard))
      }

      "takes the new name and description when they're preferred" in {
        TaskMerger.mergePrioNew(existing, scraped) shouldBe existing.copy(
          name = scraped.name,
          description = scraped.description,
          leagues6Props = Some(hard)
        )
      }

      "takes corrected details when the league has been imported before" in {
        val imported = existing.copy(leagues6Props = Some(easy))
        TaskMerger.mergePrioExisting(imported, scraped).leagues6Props shouldBe Some(hard)
        TaskMerger.mergePrioNew(imported, scraped).leagues6Props shouldBe Some(hard)
      }
    }

    "merging exact matches" - {
      def scraped(id: Int, properties: TrailblazerTaskProperties): LeagueTask =
        LeagueTask(id, existing.name, existing.description, leagues6Props = Some(properties))

      "leaves out tasks whose name or description differs" in {
        val renamed = scraped(id = 1, easy).copy(name = "Defeat a goblin")
        val reworded = scraped(id = 2, easy).copy(description = "Defeat any Goblin.")
        TaskMerger.mergeExact(List(existing), List(renamed, reworded)) shouldBe List.empty
      }

      "pairs tasks that share a name and description in the order they're listed" in {
        val other = existing.copy(id = 41)
        val merged = TaskMerger.mergeExact(
          List(existing, other),
          List(scraped(id = 1, easy), scraped(id = 2, hard))
        ).map(_.mergedTask)

        merged shouldBe List(
          existing.copy(leagues6Props = Some(easy)),
          other.copy(leagues6Props = Some(hard))
        )
      }

      "leaves out a task with different details for a league that the existing one is already in" in {
        val imported = existing.copy(leagues6Props = Some(easy))
        TaskMerger.mergeExact(List(imported), List(scraped(id = 2, hard))) shouldBe List.empty
      }

      "pairs tasks that already have the same details, whatever order they're listed in" in {
        val first = existing.copy(leagues6Props = Some(easy))
        val second = existing.copy(id = 41, leagues6Props = Some(hard))
        val merged = TaskMerger.mergeExact(
          List(first, second),
          List(scraped(id = 1, hard), scraped(id = 2, easy))
        ).map(_.mergedTask)

        merged shouldBe List(first, second)
      }

      "pairs a new task with an existing one that isn't in its league yet" in {
        val imported = existing.copy(leagues6Props = Some(easy))
        val other = existing.copy(id = 41)
        val merged = TaskMerger.mergeExact(
          List(imported, other),
          List(scraped(id = 1, easy), scraped(id = 2, hard))
        ).map(_.mergedTask)

        merged shouldBe List(imported, other.copy(leagues6Props = Some(hard)))
      }

      "uses each new task once" in {
        val decisions = TaskMerger.mergeExact(
          List(existing, existing.copy(id = 41)),
          List(scraped(id = 1, easy))
        )
        decisions.map(_.existingTask.id) shouldBe List(existing.id)
      }
    }
  }
}
