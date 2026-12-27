package com.leagueplans.ui.model.player

import com.leagueplans.common.model.Item
import com.leagueplans.ui.model.player.item.{RetiredItems, UnknownItem}

import scala.scalajs.js

object LazyItems {
  /** @param json the items as parsed from items.json, each with an `id` */
  def apply(json: js.Array[js.Dynamic], retired: RetiredItems): LazyItems =
    new LazyItems(LazyData.keyed(json)(Item.ID(_)), retired)
}

/** The game's items, decoded as they're first looked up. There are tens of thousands of them, while a
  * plan only refers to a few hundred.
  *
  * Looking up an item with `apply` always gives one: the item that a merged one became, a gone one as
  * it was when it was last seen, or an [[UnknownItem]]. Everything else, such as `get` and `contains`,
  * only knows the items that are in the game now.
  */
final class LazyItems private (json: Map[Item.ID, js.Dynamic], retired: RetiredItems) extends LazyData[Item.ID, Item](json) {
  override def default(id: Item.ID): Item =
    get(retired.current(id)).orElse(retired.whenLastSeen(id)).getOrElse(UnknownItem(id))
}
