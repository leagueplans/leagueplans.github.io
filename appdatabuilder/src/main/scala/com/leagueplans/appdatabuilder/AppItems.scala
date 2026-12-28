package com.leagueplans.appdatabuilder

import com.leagueplans.common.model.AcceptedItems.Retirement
import com.leagueplans.common.model.{AcceptedItems, InfoboxKey, Item, ItemData, RetiredItem}

/** Turns the accepted items into the form that the app reads them in */
object AppItems {
  def items(accepted: AcceptedItems): Vector[Item] =
    accepted.items.map((key, id, data) => toItem(id, key, data)).sorted

  def retiredItems(accepted: AcceptedItems): Vector[RetiredItem] =
    accepted.retired.toVector.sortBy((id, _) => id: Int).map {
      case (id, Retirement.MergedInto(into)) => RetiredItem.MergedInto(id, into)
      case (id, Retirement.Gone(key, data)) => RetiredItem.Gone(toItem(id, key, data))
    }

  private def toItem(id: Item.ID, key: InfoboxKey, data: ItemData): Item =
    Item(
      id = id,
      gameID = data.gameID,
      name = data.name,
      examine = data.examine,
      // The app addresses images by item ID, while the scrape addresses them by wiki page.
      images = data.images.map(image => (image.bin, Item.Image.Path(s"$id/${image.fileName}"))),
      bankable = data.bankable,
      stackable = data.stackable,
      noteable = data.noteable,
      equipmentType = data.equipmentType,
      infobox = key
    )
}
