package com.leagueplans.ui.dom.planning.player.item

import cats.data.NonEmptyList
import com.leagueplans.common.model.{InfoboxKey, Item}
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class ItemQueryTest extends AnyFreeSpec with Matchers {
  private val poisonedArrow = Item(
    Item.ID(1),
    gameID = None,
    name = "Bronze arrow",
    examine = "",
    NonEmptyList.one((Item.Image.Bin(1), Item.Image.Path("1/1.png"))),
    Item.Bankable.Yes(stacks = true),
    stackable = true,
    noteable = false,
    equipmentType = None,
    infobox = InfoboxKey(1, List("Poison"))
  )

  "ItemQuery" - {
    "matches any part of the full name, ignoring case and the spaces around the search" in {
      List("arrow", "poison", " BRONZE ", "arrow (poi").foreach(query =>
        withClue(query)(ItemQuery.matches(poisonedArrow, query) shouldBe true)
      )
      ItemQuery.matches(poisonedArrow, "iron arrow") shouldBe false
    }

    "finds an item whose version has brackets of its own" in {
      val waterskin = poisonedArrow.copy(name = "Waterskin", infobox = InfoboxKey(1, List("(4)")))
      ItemQuery.matches(waterskin, "waterskin (4)") shouldBe true
    }

    "counts a search of only spaces as empty" in {
      ItemQuery.isEmpty("  ") shouldBe true
      ItemQuery.isEmpty(" a ") shouldBe false
    }
  }
}
