package com.leagueplans.ui.model.player

import cats.data.NonEmptyList
import com.leagueplans.common.model.{GridTile, InfoboxKey, Item}
import com.leagueplans.ui.model.player.item.{Depository, ItemStack}
import com.leagueplans.ui.model.player.item.Depository.Kind
import org.scalacheck.Gen
import org.scalatest.Assertion
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers
import org.scalatestplus.scalacheck.ScalaCheckDrivenPropertyChecks

final class CacheTest extends AnyFreeSpec with Matchers with ScalaCheckDrivenPropertyChecks {
  private def item(id: Int, name: String, stackable: Boolean, bankable: Item.Bankable): Item =
    Item(
      Item.ID(id),
      gameID = None,
      name,
      examine = "",
      NonEmptyList.one((Item.Image.Bin(1), Item.Image.Path("1/1.png"))),
      bankable,
      stackable,
      noteable = true,
      equipmentType = None,
      infobox = InfoboxKey(id, List.empty)
    )

  private val coins = item(1, "Coins", stackable = true, Item.Bankable.Yes(stacks = true))
  private val logs = item(2, "Logs", stackable = false, Item.Bankable.Yes(stacks = true))
  private val clue = item(3, "Clue scroll", stackable = false, Item.Bankable.Yes(stacks = false))
  private val present = item(4, "A big present", stackable = false, Item.Bankable.No)
  private val items = List(coins, logs, clue, present)
  private val cache =
    Cache(items.map(i => i.id -> i).toMap, Map.empty, Map.empty, Map.empty, Map.empty)

  private def slotsFilled(kind: Kind, contents: ((Item, Boolean), Int)*): Int =
    cache.slotsFilled(Depository(contents.map { case ((item, noted), n) => (item.id, noted) -> n }.toMap, kind))

  "Cache" - {
    "itemise" - {
      "lists stacks by their full name, unnoted before noted" in {
        def dart(id: Int, variant: String): Item =
          item(id, "Bronze dart", stackable = true, Item.Bankable.Yes(stacks = true)).copy(infobox = InfoboxKey(id, List(variant)))

        // Several, so that they don't fall into order by chance
        val darts = List("A", "B", "C", "D", "E", "F").zip(List(9, 6, 10, 5, 8, 7)).map((variant, id) => dart(id, variant))
        val contents = darts.map(dart => (dart.id, false) -> 1).toMap ++
          Map((logs.id, true) -> 4, (logs.id, false) -> 1, (coins.id, false) -> 1)

        val stacks =
          cache.copy(items = (darts ++ items).map(i => i.id -> i).toMap).itemise(Depository(contents, Kind.Inventory))
        stacks shouldBe
          darts.map(ItemStack(_, noted = false, 1)) ++
          List(ItemStack(coins, noted = false, 1), ItemStack(logs, noted = false, 1), ItemStack(logs, noted = true, 4))
      }
    }

    "groups grid tiles by their row and by their column" in {
      val tiles = List(GridTile(1, "A", row = 1, column = 1), GridTile(2, "B", row = 1, column = 2), GridTile(3, "C", row = 2, column = 1))
      val grid = cache.copy(gridTiles = tiles.map(tile => tile.id -> tile).toMap)
      grid.gridTilesByRow shouldBe Map(1 -> Set(1, 2), 2 -> Set(3))
      grid.gridTilesByColumn shouldBe Map(1 -> Set(1, 3), 2 -> Set(2))
    }

    "slotsFilled" - {
      "gives a stackable or noted item one slot, however many there are" in {
        slotsFilled(Kind.Inventory, (coins, false) -> 10000, (logs, true) -> 500) shouldBe 2
      }

      "gives each unstackable item in the inventory its own slot" in {
        slotsFilled(Kind.Inventory, (logs, false) -> 5, (coins, false) -> 10000) shouldBe 6
      }

      "stacks items in the bank, apart from those that don't stack there" in {
        slotsFilled(Kind.Bank, (logs, false) -> 500, (clue, false) -> 3) shouldBe 4
      }

      "counts more items than could be listed" in {
        slotsFilled(Kind.Inventory, (logs, false) -> Int.MaxValue, (clue, false) -> Int.MaxValue) shouldBe Int.MaxValue
      }

      "agrees with the number of stacks the contents are shown as" in {
        val contents = Gen.mapOf(for {
          item <- Gen.oneOf(items)
          noted <- Gen.oneOf(true, false)
          count <- Gen.choose(0, 40)
        } yield (item.id, noted) -> count)

        forAll(contents, Gen.oneOf(Kind.Inventory, Kind.Bank, Kind.EquipmentSlot.Head)) { (contents, kind) =>
          val depository = Depository(contents, kind)
          cache.slotsFilled(depository) shouldBe cache.itemise(depository).size: Assertion
        }
      }
    }
  }
}
