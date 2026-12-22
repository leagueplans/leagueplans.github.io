package com.leagueplans.ui.model.player

import cats.data.NonEmptyList
import com.leagueplans.common.model.{InfoboxKey, Item}
import com.leagueplans.ui.model.player.item.Depository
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
