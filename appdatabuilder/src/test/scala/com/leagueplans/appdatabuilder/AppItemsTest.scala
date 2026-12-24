package com.leagueplans.appdatabuilder

import cats.data.NonEmptyList
import com.leagueplans.common.model.AcceptedItems.Retirement
import com.leagueplans.common.model.{AcceptedItems, EquipmentType, InfoboxKey, Item, ItemData, RetiredItem}
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class AppItemsTest extends AnyFreeSpec with Matchers {
  private val infobox = InfoboxKey(1, List("Uncharged"))

  private val data =
    ItemData(
      gameID = Some(4151),
      name = "Abyssal whip",
      examine = "A weapon from the abyss.",
      NonEmptyList.of(ItemData.Image(Item.Image.Bin(1), "png", "hash", "sha1")),
      Item.Bankable.Yes(stacks = true),
      stackable = false,
      noteable = true,
      equipmentType = Some(EquipmentType.Weapon)
    )

  private val item =
    Item(
      Item.ID(10),
      gameID = Some(4151),
      name = "Abyssal whip",
      examine = "A weapon from the abyss.",
      NonEmptyList.of((Item.Image.Bin(1), Item.Image.Path("10/1.png"))),
      Item.Bankable.Yes(stacks = true),
      stackable = false,
      noteable = true,
      equipmentType = Some(EquipmentType.Weapon),
      infobox = infobox
    )

  "AppItems" - {
    "keeps everything about an item but its images' digests, and finds the images by its ID" in {
      AppItems.items(AcceptedItems(nextID = 11, Vector((infobox, Item.ID(10), data)), retired = Map.empty)) shouldBe Vector(item)
    }

    "keeps the same for an item that's gone" in {
      val retired = Map(Item.ID(10) -> Retirement.Gone(infobox, data))
      AppItems.retiredItems(AcceptedItems(nextID = 11, Vector.empty, retired)) shouldBe Vector(RetiredItem.Gone(item))
    }
  }
}
