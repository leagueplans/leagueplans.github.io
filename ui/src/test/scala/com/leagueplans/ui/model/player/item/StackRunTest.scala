package com.leagueplans.ui.model.player.item

import cats.data.NonEmptyList
import com.leagueplans.common.model.{InfoboxKey, Item}
import com.leagueplans.ui.model.player.Cache
import com.leagueplans.ui.model.player.item.Depository.Kind
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class StackRunTest extends AnyFreeSpec with Matchers {
  private def item(id: Int, name: String, stackable: Boolean): Item =
    Item(
      Item.ID(id),
      gameID = None,
      name,
      examine = "",
      NonEmptyList.one((Item.Image.Bin(1), Item.Image.Path("1/1.png"))),
      Item.Bankable.Yes(stacks = true),
      stackable,
      noteable = true,
      equipmentType = None,
      infobox = InfoboxKey(id, List.empty)
    )

  private val coins = item(1, "Coins", stackable = true)
  private val logs = item(2, "Logs", stackable = false)
  private val shrimps = item(3, "Shrimps", stackable = false)
  private val cache =
    Cache(List(coins, logs, shrimps).map(i => i.id -> i).toMap, Map.empty, Map.empty, Map.empty, Map.empty)

  private def inventory(contents: (Item, Int)*): Depository =
    Depository(contents.map((item, n) => (item.id, false) -> n).toMap, Kind.Inventory)

  private def one(item: Item): ItemStack =
    ItemStack(item, noted = false, quantity = 1)

  "StackRun" - {
    val few = cache.stackRuns(inventory(shrimps -> 2, coins -> 500, logs -> 3))
    // More than there could be memory for, if they were listed
    val huge = cache.stackRuns(inventory(coins -> 500, logs -> Int.MaxValue, shrimps -> Int.MaxValue))

    "counts stacks that are the same together, numbered by their place among them all" in {
      few shouldBe List(
        StackRun(ItemStack(coins, noted = false, quantity = 500), first = 0, count = 1),
        StackRun(one(logs), first = 1, count = 3),
        StackRun(one(shrimps), first = 4, count = 2)
      )
    }

    "listFrom" - {
      "lists the stacks one by one from an index" in {
        StackRun.listFrom(few, index = 3).toList shouldBe
          List(one(logs) -> 3L, one(shrimps) -> 4L, one(shrimps) -> 5L)
        StackRun.listFrom(few, index = 6).toList shouldBe empty
      }

      "only makes as many as are taken" in {
        StackRun.listFrom(huge, index = 28).take(2).toList shouldBe List(one(logs) -> 28L, one(logs) -> 29L)
        cache.itemise(inventory(logs -> Int.MaxValue), limit = 2) shouldBe List(one(logs), one(logs))
      }
    }

    "countFrom" - {
      "counts the stacks from an index" in {
        StackRun.countFrom(few, index = 0) shouldBe 6
        StackRun.countFrom(few, index = 3) shouldBe 3
        StackRun.countFrom(few, index = 10) shouldBe 0
      }

      "stops at the largest number an amount can be" in {
        StackRun.countFrom(huge, index = 28) shouldBe Int.MaxValue
      }
    }
  }
}
