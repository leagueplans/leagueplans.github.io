package com.leagueplans.ui.model.player

import com.leagueplans.common.model.{GridTile, Item, LeagueTask, RetiredItem}
import com.leagueplans.ui.model.player.diary.DiaryTask
import com.leagueplans.ui.model.player.item.{Depository, ItemStack, RetiredItems, StackRun, UnknownItem}
import com.leagueplans.ui.model.player.shop.Shops
import io.circe.Decoder
import io.circe.scalajs.decodeJs
import org.scalajs.dom
import org.scalajs.macrotaskexecutor.MacrotaskExecutor.Implicits.global

import scala.concurrent.Future
import scala.scalajs.js
import scala.scalajs.js.JSConverters.JSRichFutureNonThenable
import scala.scalajs.js.annotation.JSImport

object Cache {
  def apply(
    items: Set[Item],
    quests: Set[Quest],
    diaryTasks: Set[DiaryTask],
    leagueTasks: Set[LeagueTask],
    gridTiles: Set[GridTile]
  ): Cache =
    Cache(
      items.map(item => item.id -> item).toMap,
      quests.map(quest => quest.id -> quest).toMap.withDefault(UnknownTask.quest),
      diaryTasks.map(task => task.id -> task).toMap.withDefault(UnknownTask.diaryTask),
      leagueTasks.map(task => task.id -> task).toMap.withDefault(UnknownTask.leagueTask),
      gridTiles.map(task => task.id -> task).toMap.withDefault(UnknownTask.gridTile),
      RetiredItems.none
    )
    
  /** Reads the game data. The files are fetched rather than bundled with the code, so that the page
    * and the projection worker share one download through the browser's cache. */
  def load(): js.Promise[Either[(String, Throwable), Cache]] =
    // The imports are read inside the dynamic import, which keeps them out of the main module
    js.dynamicImport(
      DataUrls(
        DataUrls.items,
        DataUrls.retiredItems,
        DataUrls.quests,
        DataUrls.diaryTasks,
        DataUrls.leagueTasks,
        DataUrls.gridTiles,
        DataUrls.shops
      )
    ).toFuture
      .flatMap(load)
      // The import fails if its script can't be fetched
      .recover { case error => Left(("game data", error)) }
      .toJSPromise

  private def load(urls: DataUrls): Future[Either[(String, Throwable), Cache]] = {
    // Started together, so that they download in parallel
    val items = fetchJson("items", urls.items)
    val retiredItems = fetchJson("retired items", urls.retiredItems)
    val quests = fetchJson("quests", urls.quests)
    val diaryTasks = fetchJson("diary tasks", urls.diaryTasks)
    val leagueTasks = fetchJson("league tasks", urls.leagueTasks)
    val gridTiles = fetchJson("grid tiles", urls.gridTiles)
    val shops = fetchJson("shops", urls.shops)

    (for {
      itemsJson <- items
      retiredItemsJson <- retiredItems
      questsJson <- quests
      diaryTasksJson <- diaryTasks
      leagueTasksJson <- leagueTasks
      gridTilesJson <- gridTiles
      shopsJson <- shops
    } yield for {
      itemsJson <- itemsJson
      retiredItems <- retiredItemsJson.flatMap(decode[List[RetiredItem]]("retired items", _)).map(RetiredItems(_))
      quests <- questsJson.flatMap(decode[Set[Quest]]("quests", _))
      diaryTasks <- diaryTasksJson.flatMap(decode[Set[DiaryTask]]("diary tasks", _))
      leagueTasksJson <- leagueTasksJson
      gridTiles <- gridTilesJson.flatMap(decode[Set[GridTile]]("grid tiles", _))
      shops <- shopsJson.flatMap(Shops.fromJson(_).left.map(("shops", _)))
    } yield Cache(
      LazyItems(itemsJson.asInstanceOf[js.Array[js.Dynamic]], retiredItems),
      quests.map(quest => quest.id -> quest).toMap.withDefault(UnknownTask.quest),
      diaryTasks.map(task => task.id -> task).toMap.withDefault(UnknownTask.diaryTask),
      LazyData(leagueTasksJson.asInstanceOf[js.Array[js.Dynamic]], UnknownTask.leagueTask),
      gridTiles.map(tile => tile.id -> tile).toMap.withDefault(UnknownTask.gridTile),
      retiredItems,
      shops
    ))
  }

  private def fetchJson(key: String, url: String): Future[Either[(String, Throwable), js.Any]] =
    dom.fetch(url).toFuture
      .flatMap(response =>
        if (response.ok) response.json().toFuture.map(Right(_))
        else Future.successful(Left((key, RuntimeException(s"HTTP ${response.status} for $url"))))
      )
      .recover { case error => Left((key, error)) }

  private def decode[T : Decoder](key: String, json: js.Any): Either[(String, Throwable), T] =
    decodeJs[T](json).left.map((key, _))

  /** Where the game data is served from. Imported dynamically, since the imports can only be
    * resolved by Vite, not in tests. */
  private final case class DataUrls(
    items: String,
    retiredItems: String,
    quests: String,
    diaryTasks: String,
    leagueTasks: String,
    gridTiles: String,
    shops: String
  )

  private object DataUrls {
    @js.native @JSImport("@gameData/items.json?url", JSImport.Default)
    def items: String = js.native

    @js.native @JSImport("@gameData/retiredItems.json?url", JSImport.Default)
    def retiredItems: String = js.native

    @js.native @JSImport("/data/quests.json?url", JSImport.Default)
    def quests: String = js.native

    @js.native @JSImport("/data/diaryTasks.json?url", JSImport.Default)
    def diaryTasks: String = js.native

    @js.native @JSImport("/data/leagueTasks.json?url", JSImport.Default)
    def leagueTasks: String = js.native

    @js.native @JSImport("/data/gridMaster.json?url", JSImport.Default)
    def gridTiles: String = js.native

    @js.native @JSImport("@gameData/shops.json?url", JSImport.Default)
    def shops: String = js.native
  }
}

/** The game's data. Looking up a quest, task, or tile with `apply` always gives one, which is an
  * [[UnknownTask]] if it isn't here, as [[LazyItems]] does for items. */
final case class Cache(
  items: Map[Item.ID, Item],
  quests: Map[Int, Quest],
  diaryTasks: Map[Int, DiaryTask],
  leagueTasks: Map[Int, LeagueTask],
  gridTiles: Map[Int, GridTile],
  retiredItems: RetiredItems = RetiredItems.none,
  shops: Shops = Shops.none
) {
  /** What's wrong with a part of a plan that uses an item, if the item isn't in the game */
  def problemWith(id: Item.ID): Option[String] =
    Option.unless(items.contains(retiredItems.current(id)))(
      retiredItems.whenLastSeen(id).fold(UnknownItem.problem)(item => s"${item.fullName} is no longer in the game")
    )

  /** The stacks that a place's contents are shown as, in order */
  def stackRuns(depository: Depository): List[StackRun] = {
    val stacks =
      depository
        .contents
        .toList
        .map { case ((id, noted), count) => (items(id), noted, count) }
        .sortBy((item, noted, _) => (item.fullName, noted))
        .map { (item, noted, quantity) =>
          if (isStacked(item, noted, depository.kind)) (ItemStack(item, noted, quantity), 1)
          else (ItemStack(item, noted, quantity = 1), quantity)
        }
        .filter((_, count) => count > 0)

    stacks
      .zip(stacks.scanLeft(0L) { case (index, (_, count)) => index + count })
      .map { case ((stack, count), first) => StackRun(stack, first, count) }
  }

  /** Lists the stacks in [[stackRuns]] one by one.
    *
    * @param limit how many to list at most. A plan can hold billions, so set this for anything that
    *              the user's plan decides.
    */
  def itemise(depository: Depository, limit: Int = Int.MaxValue): List[ItemStack] =
    StackRun.listFrom(stackRuns(depository), index = 0).take(limit).map((stack, _) => stack).toList

  /** How many slots a place's contents fill, which is how many stacks are in [[stackRuns]]. This is
    * much quicker, as they needn't be sorted. */
  def slotsFilled(depository: Depository): Int =
    depository
      .contents
      .iterator
      .map { case ((id, noted), count) =>
        if (isStacked(items(id), noted, depository.kind)) 1L else math.max(count, 0).toLong
      }
      .sum
      .min(Int.MaxValue)
      .toInt

  private def isStacked(item: Item, noted: Boolean, depository: Depository.Kind): Boolean =
    item.stackable || noted || (
      depository == Depository.Kind.Bank && item.bankable == Item.Bankable.Yes(stacks = true)
    )
    
  val gridTilesByColumn: Map[Int, Set[Int]] =
    gridTiles.values.groupBy(_.column).map((column, tiles) => column -> tiles.map(_.id).toSet)
    
  val gridTilesByRow: Map[Int, Set[Int]] =
    gridTiles.values.groupBy(_.row).map((row, tiles) => row -> tiles.map(_.id).toSet)
}
