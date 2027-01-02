package com.leagueplans.ui.dom.planning.player.diary

import com.leagueplans.ui.dom.planning.player.task.TaskDetailsTab.Progress
import com.leagueplans.ui.model.player.Cache
import com.leagueplans.ui.model.player.diary.{DiaryRegion, DiaryTask, DiaryTier}
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class DiaryTaskListTest extends AnyFreeSpec with Matchers {
  import DiaryRegion.{Ardougne, Varrock}
  import DiaryTier.{Easy, Elite}

  private val tasks = List(
    DiaryTask(1, Varrock, Elite, "1"),
    DiaryTask(2, Ardougne, Elite, "2"),
    DiaryTask(3, Varrock, Easy, "3"),
    DiaryTask(5, Ardougne, Easy, "5"),
    DiaryTask(4, Ardougne, Easy, "4")
  )
  private val cache = Cache(Set.empty, Set.empty, tasks.toSet, Set.empty, Set.empty)

  private def shown(
    completed: Set[Int] = Set.empty,
    region: Option[DiaryRegion] = None,
    tier: Option[DiaryTier] = None,
    progress: Option[Progress] = None,
    search: Option[List[DiaryTask]] = None
  ): List[Int] =
    DiaryTaskList.enumerateTasks(cache, completed, region, tier, progress, search).map(_.id)

  "DiaryTaskList" - {
    "lists tasks by tier, then region, then ID" in {
      shown() shouldBe List(4, 5, 3, 2, 1)
    }

    "keeps the order of a search's results" in {
      shown(search = Some(List(tasks(0), tasks(4), tasks(1)))) shouldBe List(1, 4, 2)
    }

    "filters by" - {
      "region" in {
        shown(region = Some(Varrock)) shouldBe List(3, 1)
      }

      "tier" in {
        shown(tier = Some(Elite)) shouldBe List(2, 1)
      }

      "progress" in {
        shown(completed = Set(4, 1), progress = Some(Progress.Complete)) shouldBe List(4, 1)
        shown(completed = Set(4, 1), progress = Some(Progress.Incomplete)) shouldBe List(5, 3, 2)
      }

      "all of them at once, within a search's results" in {
        shown(
          completed = Set(4),
          region = Some(Ardougne),
          tier = Some(Easy),
          progress = Some(Progress.Incomplete),
          search = Some(tasks)
        ) shouldBe List(5)
      }
    }
  }
}
