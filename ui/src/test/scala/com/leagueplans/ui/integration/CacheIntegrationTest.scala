package com.leagueplans.ui.integration

import com.leagueplans.common.model.{Item, RetiredItem}
import com.leagueplans.ui.model.player.item.RetiredItems
import com.leagueplans.ui.model.player.mode.Mode
import com.leagueplans.ui.model.player.Cache
import com.leagueplans.ui.testutils.{readFile, readGameData, readRetiredItems}
import org.scalatest.OptionValues
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

import scala.scalajs.js
import scala.scalajs.js.Dynamic

final class CacheIntegrationTest
  extends AnyFreeSpec
    with Matchers
    with OptionValues {

  private lazy val cache: Cache = readGameData()
  private lazy val retired: List[RetiredItem] = readRetiredItems()
  private lazy val retiredItems = RetiredItems(retired)

  private val fs = Dynamic.global.require("fs")

  private def sourceFiles(directory: String): List[String] =
    fs.readdirSync(directory, Dynamic.literal(recursive = true))
      .asInstanceOf[js.Array[String]]
      .toList
      .filter(_.endsWith(".scala"))
      .map(file => s"$directory/$file")

  "CacheIntegrationTest" - {
    "Every retired item should be known to the app" in {
      val ids = retired.map {
        case RetiredItem.MergedInto(id, _) => id
        case RetiredItem.Gone(item) => item.id
      }
      ids should not be empty
      ids.filter(cache.items.contains) shouldEqual List.empty
      ids.map(retiredItems.current).filterNot(id =>
        cache.items.contains(id) || retiredItems.whenLastSeen(id).nonEmpty
      ) shouldEqual List.empty
    }

    "Every item that the code names should be in the game, once merged items are replaced" in {
      val named = """Item\.ID\((\d+)\)""".r
      val ids =
        for {
          file <- sourceFiles("ui/src/main/scala")
          id <- named.findAllMatchIn(String(readFile(file).get)).map(_.group(1).toInt)
        } yield (file, Item.ID(id))

      ids should not be empty
      ids.filterNot((_, id) => cache.items.contains(retiredItems.current(id))) shouldEqual List.empty
    }

    "All IDs referenced in mode settings should be indexed in the cache" - Mode.all.foreach { mode =>
      mode.name - {
        "Depositories" - {
          mode.settings.initialPlayer.depositories.foreach { (kind, depository) =>
            val contents = depository.contents.keys
            if (contents.nonEmpty) {
              kind.name - {
                depository.contents.keys.foreach((id, noted) =>
                  id.toString in {
                    val item = cache.items.get(retiredItems.current(id)).value
                    if (noted) withClue("Item is noted, but the cache suggests it cannot be noted")(
                      item.noteable shouldBe true
                    ): Unit
                  }
                )
              }
            }
          }
        }

        val completedQuests = mode.settings.initialPlayer.completedQuests
        if (completedQuests.nonEmpty) {
          "Quests" - {
            completedQuests.foreach(id =>
              id.toString in (
                cache.quests.get(id) shouldBe defined
              )
            )
          }
        }

        val completedDiaries = mode.settings.initialPlayer.completedDiaryTasks
        if (completedDiaries.nonEmpty) {
          "Achievement diaries" - {
            completedDiaries.foreach(id =>
              id.toString in (
                cache.diaryTasks.get(id) shouldBe defined
              )
            )
          }
        }

        val completedLeagueTasks = mode.settings.initialPlayer.leagueStatus.completedTasks
        if (completedLeagueTasks.nonEmpty) {
          "League tasks" - {
            completedLeagueTasks.foreach(id =>
              id.toString in (
                cache.leagueTasks.get(id) shouldBe defined
              )
            )
          }
        }

        val completedTiles = mode.settings.initialPlayer.gridStatus.completedTiles
        if (completedTiles.nonEmpty) {
          "Grid tiles" - {
            completedTiles.foreach(id =>
              id.toString in (
                cache.gridTiles.get(id) shouldBe defined
              )
            )
          }
        }
      }
    }
  }
}
