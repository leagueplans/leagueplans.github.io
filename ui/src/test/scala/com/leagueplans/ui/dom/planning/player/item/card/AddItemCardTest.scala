package com.leagueplans.ui.dom.planning.player.item.card

import cats.data.NonEmptyList
import com.leagueplans.common.model.{InfoboxKey, Item}
import com.leagueplans.ui.model.plan.ItemQuantity
import com.leagueplans.ui.model.player.item.Depository.Kind
import com.leagueplans.ui.model.player.item.{ItemActions, ItemTransfer}
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class AddItemCardTest extends AnyFreeSpec with Matchers {
  private def item(bankable: Item.Bankable): Item =
    Item(
      Item.ID(1),
      gameID = None,
      "Item",
      examine = "",
      NonEmptyList.one((Item.Image.Bin(1), Item.Image.Path("1/1.png"))),
      bankable,
      stackable = false,
      noteable = true,
      equipmentType = None,
      infobox = InfoboxKey(1, List.empty)
    )

  private val logs = item(Item.Bankable.Yes(stacks = true))
  private val present = item(Item.Bankable.No)
  private val one = Some(ItemQuantity.Exact(1))
  private val max = Some(ItemQuantity.Max)

  "AddItemCard" - {
    "doesn't add an item to the bank if it can't be banked, whatever the amount" in {
      val reason = Some(ItemTransfer.Rejection.NotBankable.message)
      AddItemCard.problem(present, one, Kind.Bank, noted = false) shouldBe reason
      AddItemCard.problem(present, max, Kind.Bank, noted = false) shouldBe reason
      AddItemCard.problem(present, one, Kind.Inventory, noted = false) shouldBe None
      AddItemCard.problem(logs, one, Kind.Bank, noted = false) shouldBe None
    }

    "only adds until full where each item takes a slot of its own" in {
      AddItemCard.problem(logs, max, Kind.Inventory, noted = false) shouldBe None
      AddItemCard.problem(logs, max, Kind.Inventory, noted = true) shouldBe Some(ItemActions.fillReason)
      AddItemCard.problem(logs, max, Kind.Bank, noted = false) shouldBe Some(ItemActions.fillReason)
    }
  }
}
