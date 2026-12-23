package com.leagueplans.ui.dom.planning.player.item.drag

import cats.data.NonEmptyList
import com.leagueplans.common.model.{EquipmentType, InfoboxKey, Item}
import com.leagueplans.ui.dom.planning.player.item.drag.ItemDrag.SlotHighlight
import com.leagueplans.ui.model.player.item.Depository.Kind
import com.leagueplans.ui.model.player.item.Depository.Kind.EquipmentSlot
import com.leagueplans.ui.model.player.item.ItemActions.Holding
import com.leagueplans.ui.model.player.item.ItemTransfer.{Settings, Target}
import com.leagueplans.ui.model.player.item.{Depository, ItemTransfer}
import com.leagueplans.ui.model.player.league.LeagueStatus
import com.leagueplans.ui.model.player.skill.Stats
import com.leagueplans.ui.model.player.{GridStatus, Player}
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class ItemDragTest extends AnyFreeSpec with Matchers {
  private def item(id: Int, equipmentType: EquipmentType): Item =
    Item(
      Item.ID(id),
      gameID = None,
      s"Item $id",
      examine = "",
      NonEmptyList.one((Item.Image.Bin(1), Item.Image.Path("1/1.png"))),
      Item.Bankable.Yes(stacks = true),
      stackable = false,
      noteable = true,
      Some(equipmentType),
      infobox = InfoboxKey(1, List.empty)
    )

  private val axe = item(1, EquipmentType.Weapon)
  private val shield = item(2, EquipmentType.Shield)
  private val bow = item(3, EquipmentType.TwoHanded)
  private val helm = item(4, EquipmentType.Head)
  private val items = List(axe, shield, bow, helm).map(i => i.id -> i).toMap

  /** The highlights while an item in the inventory is dragged over the equipment */
  private def highlights(dragged: Item, worn: (EquipmentSlot, Item)*): Map[EquipmentSlot, SlotHighlight] = {
    val held = Kind.Inventory -> Depository(Map((dragged.id, false) -> 1), Kind.Inventory)
    val player =
      Player(
        Stats(),
        worn.map((slot, item) => slot -> Depository(Map((item.id, false) -> 1), slot)).toMap[Kind, Depository] + held,
        Set.empty,
        Set.empty,
        LeagueStatus(0, Set.empty, Set.empty),
        GridStatus(Set.empty)
      )
    ItemTransfer
      .plan(Holding(dragged, noted = false, Kind.Inventory), Target.Equipment, player, items, Settings.default)
      .map(ItemDrag.highlights(_, player, items))
      .getOrElse(fail("The item can't be equipped"))
  }

  "ItemDrag" - {
    "highlighting slots while an item is dragged over the equipment" - {
      "marks the item's own slot, whether or not something's there" in {
        highlights(helm) shouldBe Map(EquipmentSlot.Head -> SlotHighlight.Target)
        highlights(axe, EquipmentSlot.Weapon -> axe) shouldBe Map(EquipmentSlot.Weapon -> SlotHighlight.Target)
      }

      "marks a shield that a two-handed weapon takes off" in {
        highlights(bow, EquipmentSlot.Weapon -> axe, EquipmentSlot.Shield -> shield) shouldBe
          Map(EquipmentSlot.Weapon -> SlotHighlight.Target, EquipmentSlot.Shield -> SlotHighlight.Displaced)
      }

      "marks a two-handed weapon that a shield takes off" in {
        highlights(shield, EquipmentSlot.Weapon -> bow) shouldBe
          Map(EquipmentSlot.Weapon -> SlotHighlight.Displaced, EquipmentSlot.Shield -> SlotHighlight.Target)
      }

      "leaves slots alone that keep what they hold" in {
        highlights(shield, EquipmentSlot.Weapon -> axe, EquipmentSlot.Head -> helm) shouldBe
          Map(EquipmentSlot.Shield -> SlotHighlight.Target)
      }
    }
  }
}
