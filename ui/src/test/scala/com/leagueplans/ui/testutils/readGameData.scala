package com.leagueplans.ui.testutils

import com.leagueplans.common.model.{GridTile, Item, LeagueTask, RetiredItem}
import com.leagueplans.ui.model.player.diary.DiaryTask
import com.leagueplans.ui.model.player.item.UnknownItem
import com.leagueplans.ui.model.player.{Cache, Quest}
import io.circe.Decoder
import io.circe.parser.decode

/** Reads the real game data. The build puts the items in place before the tests run: see `gameData`
  * in build.sbt. */
def readGameData(): Cache = {
  val cache = Cache(
    read[Set[Item]]("ui/target/game-data/items.json"),
    read[Set[Quest]]("ui/src/main/web/data/quests.json"),
    read[Set[DiaryTask]]("ui/src/main/web/data/diaryTasks.json"),
    read[Set[LeagueTask]]("ui/src/main/web/data/leagueTasks.json"),
    read[Set[GridTile]]("ui/src/main/web/data/gridMaster.json")
  )
  // As the app does
  cache.copy(items = cache.items.withDefault(UnknownItem(_)))
}

/** Reads the real table of retired items, which is put in place with the items */
def readRetiredItems(): List[RetiredItem] =
  read[List[RetiredItem]]("ui/target/game-data/retiredItems.json")

private def read[T : Decoder](path: String): T =
  readFile(path)
    .flatMap(bytes => decode[T](String(bytes)).toTry)
    .fold(error => throw RuntimeException(s"Failed to read $path", error), identity)
