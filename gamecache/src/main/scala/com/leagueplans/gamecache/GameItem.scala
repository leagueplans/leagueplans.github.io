package com.leagueplans.gamecache

import com.leagueplans.common.model.EquipmentType
import net.runelite.cache.definitions.ItemDefinition

object GameItem {
  private[gamecache] def from(definition: ItemDefinition): GameItem = {
    val stacking = definition.getStackable
    GameItem(
      stackable = stacking match {
        case 0 => Some(false)
        case 1 => Some(true)
        case 2 => None
        case other => throw IllegalStateException(s"Item ${definition.getId} has an unknown kind of stacking [$other]")
      },
      stacksInBank = stacking != 2,
      noteable = hasNote(definition),
      // Some items have only a full stop
      examine = Option(definition.getExamine).filter(_.exists(_.isLetter)),
      equipmentType = equipmentType(definition.getWearPos1, definition.getWearPos2)
    )
  }

  /** Whether the item can be turned into a note. A note has the ID of its item in the same field, so
    * it's told apart by having a template, which is what's drawn behind its item. */
  private[gamecache] def hasNote(definition: ItemDefinition): Boolean =
    definition.getNotedID > 0 && !isNote(definition)

  private[gamecache] def isNote(definition: ItemDefinition): Boolean =
    definition.getNotedTemplate != -1

  /** The slot that the game puts an item in.
    *
    * The game's first position is the item's own slot, and the second is another that it covers. The
    * positions left out are parts of the body that no slot is for, such as the hair, which an item
    * can only cover.
    */
  private def equipmentType(first: Int, second: Int): Option[EquipmentType] =
    first match {
      case 0 => Some(EquipmentType.Head)
      case 1 => Some(EquipmentType.Cape)
      case 2 => Some(EquipmentType.Neck)
      case 3 if second == 5 => Some(EquipmentType.TwoHanded)
      case 3 => Some(EquipmentType.Weapon)
      case 4 => Some(EquipmentType.Body)
      case 5 => Some(EquipmentType.Shield)
      case 7 => Some(EquipmentType.Legs)
      case 9 => Some(EquipmentType.Hands)
      case 10 => Some(EquipmentType.Feet)
      case 12 => Some(EquipmentType.Ring)
      case 13 => Some(EquipmentType.Ammo)
      case _ => None
    }
}

/** What the game's own data says about an item.
  *
  * @param stackable whether the item stacks in the inventory. It's empty for items that never share a
  *                  slot in the bank, since a few of those can still be combined in the inventory,
  *                  which the game's data doesn't show.
  * @param noteable whether the item has a noted form
  * @param examine empty if the game has no text for the item
  * @param equipmentType the slot that the item goes in, if any. Some items that can't be equipped have
  *                      one too, such as logs, so this doesn't show whether an item can be.
  */
final case class GameItem(
  stackable: Option[Boolean],
  stacksInBank: Boolean,
  noteable: Boolean,
  examine: Option[String],
  equipmentType: Option[EquipmentType]
)
