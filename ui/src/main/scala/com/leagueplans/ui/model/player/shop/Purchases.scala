package com.leagueplans.ui.model.player.shop

import com.leagueplans.common.model.{Item, Shop, ShopCurrency, ShopLine, ShopMode, ShopPricing, ShopRefresh}
import com.leagueplans.ui.model.plan.Effect.BuyFromShop
import com.leagueplans.ui.model.plan.Plan
import com.leagueplans.ui.model.player.item.{Depository, ItemEffects}
import com.leagueplans.ui.model.player.{Cache, Player}

object Purchases {
  /** For when there are no shops to buy from */
  val none: Purchases = Purchases(Shops.none, ShopRefresh.World, mode = None)

  def apply(settings: Plan.Settings, cache: Cache): Purchases =
    Purchases(cache.shops, settings.shopRefresh, settings.shopMode)

  /** Why a shop has no terms for an item */
  enum Unavailable {
    case NoSuchShop
    case NotSold(shop: Shop)
    /** The shop only sells the item in other game modes */
    case OtherModes(shop: Shop)
  }

  /** How many of an item the inventory can pay with, noted or not. Logs are the only currency that
    * can be noted. */
  def held(player: Player, item: Item.ID): Long = {
    val contents = player.get(Depository.Kind.Inventory)
    contents.count(item, noted = true).toLong + contents.count(item, noted = false)
  }

  /** Takes what the inventory can pay of a cost. Notes go first, as the wiki lists the Forestry Shop's
    * logs as noted. It doesn't say whether the shop takes unnoted ones too, so those are allowed. */
  def pay(player: Player, item: Item.ID, cost: Long): Player =
    List(true, false).foldLeft((player, cost)) { case ((player, left), noted) =>
      val paid = left.min(player.get(Depository.Kind.Inventory).count(item, noted))
      (ItemEffects.change(player, Depository.Kind.Inventory, item, noted, -paid.toInt), left - paid)
    }._1
}

/** What buying from shops costs, and does to a player, in a plan's game mode
  *
  * @param refresh what fills a shop's stock again
  * @param mode what the plan's game mode is called where stock is limited to it
  */
final case class Purchases(shops: Shops, refresh: ShopRefresh, mode: Option[ShopMode]) {
  import Purchases.Unavailable

  /** The terms that a shop sells an item on. Those for the plan's game mode go ahead of the usual ones. */
  def terms(shopID: Shop.ID, item: Item.ID): Either[Unavailable, ShopLine] =
    shops.get(shopID).toRight(Unavailable.NoSuchShop).flatMap { shop =>
      val lines = shop.lines.filter(_.item == item)
      lines
        .find(_.modes.exists(mode.contains))
        .orElse(lines.find(_.modes.isEmpty))
        .toRight(if (lines.isEmpty) Unavailable.NotSold(shop) else Unavailable.OtherModes(shop))
    }

  /** What a shop sells in the plan's game mode, in the shop's order. An item is only in it once, on the
    * terms that [[terms]] gives. */
  def stock(shop: Shop): Vector[ShopLine] = {
    val inMode = shop.lines.filter(_.modes.exists(mode.contains))
    val replaced = inMode.map(_.item).toSet
    shop.lines.filter(line => line.modes.exists(mode.contains) || (line.modes.isEmpty && !replaced(line.item)))
  }

  /** How many shops sell an item in the plan's game mode. A shop with several stock tables is one shop. */
  def shopsSelling(item: Item.ID): Int =
    shops.all.filter(shop => terms(shop.id, item).isRight).map(_.pageID).toSet.size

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
    val paid = itemCosts(buy).foldLeft(player) { case (player, (item, cost)) => Purchases.pay(player, item, cost) }
    ItemEffects.change(paid, Depository.Kind.Inventory, buy.item, noted = false, buy.quantity)
  }

  /** How much more of each item a purchase costs than the inventory holds */
  def shortfall(player: Player, buy: BuyFromShop): Map[Item.ID, Long] =
    itemCosts(buy)
      .map((item, cost) => item -> (cost - Purchases.held(player, item)))
      .filter((_, short) => short > 0)
}
