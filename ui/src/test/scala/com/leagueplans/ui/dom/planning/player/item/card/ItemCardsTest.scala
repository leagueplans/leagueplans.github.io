package com.leagueplans.ui.dom.planning.player.item.card

import cats.data.NonEmptyList
import com.leagueplans.common.model.{InfoboxKey, Item}
import com.leagueplans.ui.model.player.item.Depository.Kind
import com.leagueplans.ui.model.player.item.ItemActions.Holding
import com.leagueplans.ui.model.player.item.ItemStack
import com.leagueplans.ui.model.player.item.ItemTransfer.Quantity
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class ItemCardsTest extends AnyFreeSpec with Matchers {
  private val logs = Item(
    Item.ID(1),
    gameID = None,
    name = "Logs",
    examine = "",
    NonEmptyList.one((Item.Image.Bin(1), Item.Image.Path("1/1.png"))),
    Item.Bankable.Yes(stacks = true),
    stackable = false,
    noteable = true,
    equipmentType = None,
    infobox = InfoboxKey(1, List.empty)
  )
  private val coins = logs.copy(stackable = true)

  "ItemCards" - {
    "a stack's label for screen readers" - {
      "says how many there are" in {
        ItemCards.label(ItemStack(coins, noted = false, 12500)) shouldBe "12,500 × Logs: open its card"
      }

      "says that they're noted" in {
        ItemCards.label(ItemStack(logs, noted = true, 5)) shouldBe "5 × Logs (noted): open its card"
        ItemCards.label(ItemStack(logs, noted = true, 1)) shouldBe "Logs (noted): open its card"
      }

      "leaves out the number for a single item" in {
        ItemCards.label(ItemStack(logs, noted = false, 1)) shouldBe "Logs: open its card"
      }
    }

    "a card's amount starts on" - {
      "the bank's quantity setting, for a stack in the bank" in {
        List(
          Quantity.One -> "1",
          Quantity.Five -> "5",
          Quantity.Ten -> "10",
          Quantity.X(37) -> "37",
          Quantity.All -> "Max"
        ).foreach((setting, text) =>
          withClue(setting)(ItemCards.initialAmount(Holding(logs, noted = false, Kind.Bank), setting) shouldBe text)
        )
      }

      "1, for a single item in the inventory" in {
        ItemCards.initialAmount(Holding(logs, noted = false, Kind.Inventory), Quantity.All) shouldBe "1"
      }

      "the whole stack, for notes, stackable items, and what's worn" in {
        List(
          Holding(logs, noted = true, Kind.Inventory),
          Holding(coins, noted = false, Kind.Inventory),
          Holding(logs, noted = false, Kind.EquipmentSlot.Weapon)
        ).foreach(holding => ItemCards.initialAmount(holding, Quantity.One) shouldBe "Max")
      }
    }
  }
}
