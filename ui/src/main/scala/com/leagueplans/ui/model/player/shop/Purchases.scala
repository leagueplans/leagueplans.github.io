package com.leagueplans.ui.model.player.shop

import com.leagueplans.common.model.{Item, Shop, ShopCurrency, ShopLine, ShopMode, ShopPricing, ShopRefresh}
import com.leagueplans.ui.model.plan.Effect.BuyFromShop
import com.leagueplans.ui.model.plan.Plan
import com.leagueplans.ui.model.player.item.{Depository, ItemEffects}
import com.leagueplans.ui.model.player.{Cache, Player}

object Purchases {
  /** For when there are no shops to buy from */
  val none: Purchases = Purchases(Shops.none, ShopRefresh.World, modes = Set.empty)

  def apply(settings: Plan.Settings, cache: Cache): Purchases =
    Purchases(cache.shops, settings.shopRefresh, settings.shopModes)

  /** Why a shop has no terms for an item */
  enum Unavailable {
    case NoSuchShop
    case NotSold(shop: Shop)
    /** The shop only sells the item in other game modes */
    case OtherModes(shop: Shop)
  }
}

/** What buying from shops costs, and does to a player, in a plan's game mode
  *
  * @param refresh what fills a shop's stock again
  * @param modes what the plan's game mode is called where stock is limited to it
  */
final case class Purchases(shops: Shops, refresh: ShopRefresh, modes: Set[ShopMode]) {
  import Purchases.Unavailable

  /** The terms that a shop sells an item on. Those for the plan's game mode go ahead of the usual ones. */
  def terms(shopID: Shop.ID, item: Item.ID): Either[Unavailable, ShopLine] =
    shops.get(shopID).toRight(Unavailable.NoSuchShop).flatMap { shop =>
      val lines = shop.lines.filter(_.item == item)
      lines
        .find(_.modes.exists(modes.contains))
        .orElse(lines.find(_.modes.isEmpty))
        .toRight(if (lines.isEmpty) Unavailable.NotSold(shop) else Unavailable.OtherModes(shop))
    }

  /** The price of a purchase, and how it splits up, or None if the shop doesn't sell the item */
  def quote(buy: BuyFromShop): Option[ShopPricing.Quote] =
    terms(buy.shop, buy.item).toOption.map(
      ShopPricing.quote(_, buy.quantity, buy.perRefresh, buy.arrivalStock, refresh)
    )

  /** The items that a purchase takes. Points aren't tracked, so they're left out. */
  def itemCosts(buy: BuyFromShop): Map[Item.ID, Long] =
    quote(buy).fold(Map.empty)(_.total.collect { case (ShopCurrency.OfItem(item), amount) => item -> amount })

  /** Everything bought goes to the inventory, which pays what it can. The items are added even if the
    * shop doesn't sell them or the player can't pay, so that the rest of the plan isn't thrown off by
    * one mistake, which the plan shows as a problem. */
  def apply(player: Player, buy: BuyFromShop): Player = {
    val inventory = Depository.Kind.Inventory
    val paid = itemCosts(buy).foldLeft(player) { case (player, (item, cost)) =>
      val held = player.get(inventory).count(item, noted = false)
      ItemEffects.change(player, inventory, item, noted = false, -cost.min(held).toInt)
    }
    ItemEffects.change(paid, inventory, buy.item, noted = false, buy.quantity)
  }

  /** How much more of each item a purchase costs than the inventory holds */
  def shortfall(player: Player, buy: BuyFromShop): Map[Item.ID, Long] =
    itemCosts(buy)
      .map((item, cost) => item -> (cost - player.get(Depository.Kind.Inventory).count(item, noted = false)))
      .filter((_, short) => short > 0)
}
