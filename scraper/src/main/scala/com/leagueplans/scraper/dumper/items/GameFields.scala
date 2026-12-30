package com.leagueplans.scraper.dumper.items

import com.leagueplans.common.model.{EquipmentType, Item}
import com.leagueplans.gamecache.GameItem
import com.leagueplans.scraper.wiki.model.{ItemInfobox, WikiItem}

object GameFields {
  /** @param description what it's called in the scrape's report */
  enum Field(val description: String) {
    case Examine extends Field("examine text")
    case StacksInBank extends Field("stacking in the bank")
    case Stackable extends Field("stacking in the inventory")
    case Noteable extends Field("whether it can be noted")
    case Slot extends Field("equipment slot")
  }

  /** Takes each field from the game's data, if that can say, and otherwise from the wiki.
    *
    * An infobox can list several game IDs, for items that the wiki treats as one. If those differ on
    * a field, the wiki's value is used, as it at least describes one item throughout.
    *
    * The wiki always decides whether an item can be banked or equipped. The game's data doesn't say
    * whether it can be banked, and gives slots to items that can't be equipped.
    *
    * @param maybeSlot the wiki's slot for the item, if it can be equipped
    * @param gameItems the game's items by their IDs in the game
    */
  def resolve(item: ItemInfobox, maybeSlot: Option[EquipmentType], gameItems: Map[Int, GameItem]): GameFields = {
    val candidates = item.ids.collect { case WikiItem.GameID.Live(id) => id }.flatMap(gameItems.get)

    def choose[T](field: Field, fromWiki: T)(fromGame: GameItem => Option[T]): (T, Option[Field]) =
      candidates.map(fromGame).distinct match {
        case Nil | List(None) => (fromWiki, None)
        case List(Some(value)) => (value, None)
        case _ => (fromWiki, Some(field))
      }

    val (examine, examineDiffers) = choose(Field.Examine, item.examine)(_.examine)
    val (bankable, bankDiffers) = item.bankable match {
      case Item.Bankable.No => (Item.Bankable.No, None)
      case fromWiki: Item.Bankable.Yes =>
        choose[Item.Bankable](Field.StacksInBank, fromWiki)(item => Some(Item.Bankable.Yes(item.stacksInBank)))
    }
    val (stackable, stackableDiffers) = choose(Field.Stackable, item.stackable)(_.stackable)
    val (noteable, noteableDiffers) = choose(Field.Noteable, item.noteable)(item => Some(item.noteable))
    val (slot, slotDiffers) = maybeSlot match {
      case None => (None, None)
      case Some(fromWiki) =>
        val (slot, differs) = choose(Field.Slot, fromWiki)(_.equipmentType)
        (Some(slot), differs)
    }

    GameFields(
      examine,
      bankable,
      stackable,
      noteable,
      slot,
      List(examineDiffers, bankDiffers, stackableDiffers, noteableDiffers, slotDiffers).flatten
    )
  }
}

/** The fields of an item that the game's data can give
  *
  * @param disputed the fields that the item's game IDs differ on, for which the wiki's value was used
  */
final case class GameFields(
  examine: String,
  bankable: Item.Bankable,
  stackable: Boolean,
  noteable: Boolean,
  equipmentType: Option[EquipmentType],
  disputed: List[GameFields.Field]
)
