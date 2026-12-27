package com.leagueplans.ui.dom.planning.player.item.bank

import cats.data.NonEmptyList
import com.leagueplans.common.model.{InfoboxKey, Item}
import com.leagueplans.ui.model.player.item.Depository
import com.leagueplans.ui.model.player.mode.MainGame
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class AddResultsTest extends AnyFreeSpec with Matchers {
  "summary" - {
    "names the place that items will be added to" in {
      AddResults.summary(4, Depository.Kind.Inventory) shouldBe "Add to the inventory: 4 items match."
      AddResults.summary(4, Depository.Kind.Bank) shouldBe "Add to the bank: 4 items match."
      AddResults.summary(1, Depository.Kind.Bank) shouldBe "Add to the bank: 1 item matches."
    }

    "says when only some of the matches are shown" in {
      AddResults.summary(98, Depository.Kind.Bank) shouldBe "Add to the bank: 98 items match, showing the first 30."
      AddResults.summary(31, Depository.Kind.Bank) shouldBe "Add to the bank: 31 items match, showing the first 30."
      AddResults.summary(12754, Depository.Kind.Bank) shouldBe "Add to the bank: 12,754 items match, showing the first 30."
      AddResults.summary(30, Depository.Kind.Bank) shouldBe "Add to the bank: 30 items match."
    }

    "says when nothing matches" in {
      AddResults.summary(0, Depository.Kind.Inventory) shouldBe "No items match."
    }
  }

  "held" - {
    val logs = Item(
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

    def held(inventory: Map[(Item.ID, Boolean), Int], bank: Map[(Item.ID, Boolean), Int]): String =
      AddResults.held(logs, MainGame.settings.initialPlayer.copy(depositories = Map(
        Depository.Kind.Inventory -> Depository(inventory, Depository.Kind.Inventory),
        Depository.Kind.Bank -> Depository(bank, Depository.Kind.Bank)
      )))

    "counts the item and its notes in the inventory, and what's in the bank" in {
      held(
        inventory = Map((logs.id, false) -> 3, (logs.id, true) -> 1200, (Item.ID(2), false) -> 5),
        bank = Map((logs.id, false) -> 40)
      ) shouldBe "1,203 in inventory · 40 in bank"
    }

    "leaves out a place that holds none" in {
      held(inventory = Map.empty, bank = Map((logs.id, false) -> 40)) shouldBe "40 in bank"
      held(inventory = Map((logs.id, false) -> 3), bank = Map.empty) shouldBe "3 in inventory"
      held(inventory = Map.empty, bank = Map.empty) shouldBe ""
    }
  }
}
