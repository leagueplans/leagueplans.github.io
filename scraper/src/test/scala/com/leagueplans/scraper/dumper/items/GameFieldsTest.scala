package com.leagueplans.scraper.dumper.items

import cats.data.NonEmptyList
import com.leagueplans.common.model.{EquipmentType, Item}
import com.leagueplans.gamecache.GameItem
import com.leagueplans.scraper.dumper.items.GameFields.Field
import com.leagueplans.scraper.wiki.model.WikiItem.GameID
import com.leagueplans.scraper.wiki.model.{ItemInfobox, PageDescriptor}
import org.scalatest.Assertion
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class GameFieldsTest extends AnyFreeSpec with Matchers {
  /** Differs from [[gameItem]] on every field */
  private val infobox =
    ItemInfobox(
      ids = List(GameID.Live(1)),
      imageBins = NonEmptyList.one((Item.Image.Bin(1), PageDescriptor.Name.File("Pot", "png"))),
      examine = "The wiki's text.",
      bankable = Item.Bankable.Yes(stacks = true),
      stackable = true,
      noteable = true
    )
  private val wikiSlot = Some(EquipmentType.Weapon)

  private val gameItem =
    GameItem(
      stackable = Some(false),
      stacksInBank = false,
      noteable = false,
      examine = Some("The game's text."),
      equipmentType = Some(EquipmentType.TwoHanded)
    )

  private val fromWiki =
    GameFields(infobox.examine, infobox.bankable, infobox.stackable, infobox.noteable, wikiSlot, disputed = List.empty)
  private val fromGame =
    GameFields(
      "The game's text.",
      Item.Bankable.Yes(stacks = false),
      stackable = false,
      noteable = false,
      Some(EquipmentType.TwoHanded),
      disputed = List.empty
    )

  private def resolve(gameItems: (Int, GameItem)*): GameFields =
    GameFields.resolve(infobox, wikiSlot, gameItems.toMap)

  "GameFields" - {
    "takes every field from the game's data" in {
      resolve(1 -> gameItem) shouldBe fromGame
      val opposite = GameItem(Some(true), stacksInBank = true, noteable = true, Some("Another."), Some(EquipmentType.Ring))
      GameFields.resolve(infobox.copy(stackable = false, noteable = false), wikiSlot, Map(1 -> opposite)) shouldBe
        GameFields("Another.", Item.Bankable.Yes(stacks = true), true, true, Some(EquipmentType.Ring), List.empty)
    }

    "takes from the wiki what the game's data can't say" in {
      resolve(1 -> gameItem.copy(stackable = None)) shouldBe fromGame.copy(stackable = infobox.stackable)
      resolve(1 -> gameItem.copy(examine = None)) shouldBe fromGame.copy(examine = infobox.examine)
      resolve(1 -> gameItem.copy(equipmentType = None)) shouldBe fromGame.copy(equipmentType = wikiSlot)
    }

    "takes every field from the wiki" - {
      "for an item that the game's data doesn't have" in {
        resolve(2 -> gameItem) shouldBe fromWiki
      }

      "for an item with no game ID" in {
        GameFields.resolve(infobox.copy(ids = List.empty), wikiSlot, Map(1 -> gameItem)) shouldBe fromWiki
      }

      "for an item whose ID isn't from the live game" in {
        List(GameID.Beta(1), GameID.Historic(1)).foreach(id =>
          GameFields.resolve(infobox.copy(ids = List(id)), wikiSlot, Map(1 -> gameItem)) shouldBe fromWiki
        )
      }
    }

    "leaves it to the wiki whether an item can be banked or equipped" in {
      val fields = GameFields.resolve(infobox.copy(bankable = Item.Bankable.No), None, Map(1 -> gameItem))
      fields.bankable shouldBe Item.Bankable.No
      fields.equipmentType shouldBe None
    }

    "for an item with several game IDs" - {
      def resolveBoth(second: GameItem, infobox: ItemInfobox = infobox, slot: Option[EquipmentType] = wikiSlot): GameFields =
        GameFields.resolve(infobox.copy(ids = List(GameID.Live(1), GameID.Live(2))), slot, Map(1 -> gameItem, 2 -> second))

      "takes every field from the game's data if they agree" in {
        resolveBoth(gameItem) shouldBe fromGame
      }

      "takes a field that they differ on from the wiki, and says which" in {
        def test(second: GameItem, expected: GameFields, field: Field): Assertion =
          resolveBoth(second) shouldBe expected.copy(disputed = List(field))

        test(gameItem.copy(examine = Some("Another.")), fromGame.copy(examine = infobox.examine), Field.Examine)
        test(gameItem.copy(examine = None), fromGame.copy(examine = infobox.examine), Field.Examine)
        test(gameItem.copy(stacksInBank = true), fromGame.copy(bankable = infobox.bankable), Field.StacksInBank)
        test(gameItem.copy(stackable = Some(true)), fromGame.copy(stackable = infobox.stackable), Field.Stackable)
        test(gameItem.copy(stackable = None), fromGame.copy(stackable = infobox.stackable), Field.Stackable)
        test(gameItem.copy(noteable = true), fromGame.copy(noteable = infobox.noteable), Field.Noteable)
        test(gameItem.copy(equipmentType = Some(EquipmentType.Ring)), fromGame.copy(equipmentType = wikiSlot), Field.Slot)
      }

      "ignores differences that don't matter, as the item can't be banked or equipped" in {
        resolveBoth(
          gameItem.copy(stacksInBank = true, equipmentType = None),
          infobox.copy(bankable = Item.Bankable.No),
          slot = None
        ).disputed shouldBe empty
      }

      "goes by those that the game's data has" in {
        GameFields.resolve(infobox.copy(ids = List(GameID.Live(3), GameID.Live(1))), wikiSlot, Map(1 -> gameItem)) shouldBe
          fromGame
      }
    }
  }
}
