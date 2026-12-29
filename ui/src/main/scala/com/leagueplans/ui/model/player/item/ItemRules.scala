package com.leagueplans.ui.model.player.item

import com.leagueplans.common.model.Item
import com.leagueplans.ui.model.plan.Effect
import com.leagueplans.ui.model.plan.Effect.BuyFromShop
import com.leagueplans.ui.model.player.Player
import com.leagueplans.ui.model.player.shop.Purchases

object ItemRules {
  /** The effects that change what a player holds, or where it can go */
  type Change = ItemEffects.Change | BuyFromShop
}

/** What the game's data says that effects do to a player's items. The page and the projection worker
  * both work with it, so that they agree. */
final case class ItemRules(items: Item.ID => Item, purchases: Purchases) {
  def apply(player: Player, effect: ItemRules.Change): Player =
    effect match {
      case buy: BuyFromShop => purchases(player, buy)
      case change: ItemEffects.Change => ItemEffects(player, change, items)
    }

  /** How many more of each item an effect tries to take from a place than the place holds, keyed by
    * the item, the place, and whether it's noted. The effect takes what's there, and the plan shows
    * the rest as a problem. */
  def shortfall(player: Player, effect: Effect): Map[(Item.ID, Depository.Kind, Boolean), Long] =
    effect match {
      case buy: BuyFromShop =>
        purchases.shortfall(player, buy).map((item, short) => (item, Depository.Kind.Inventory, false) -> short)
      case change: (Effect.AddItem | Effect.MoveItem) =>
        ItemEffects.shortfall(change, player).map((key, short) => key -> short.toLong).toMap
      case _ =>
        Map.empty
    }
}
