package com.leagueplans.ui.model.player.shop

import com.leagueplans.common.model.{Item, Shop, ShopLine, ShopPricing, ShopRefresh}
import com.leagueplans.ui.model.plan.Effect.BuyFromShop
import com.leagueplans.ui.model.player.Player
import com.leagueplans.ui.model.player.item.{Depository, ItemEffects}

object PurchaseDraft {
  /** What a shop has left for the next purchase, and how many it's sold since it was full. Stock is
    * counted in bundles, for something that's sold in them. */
  final case class Shelf(stock: Option[Int], sold: Int)

  /** Where the last of a purchase leaves the shop. Once the player has bought as many as they mean to
    * each time, the next is bought from a shop that's full again. */
  def shelf(line: ShopLine, bought: Option[BuyFromShop], refresh: ShopRefresh): Shelf =
    line.stock match {
      case None => Shelf(None, sold = 0)
      case Some(stock) =>
        val full = stock.max(1)
        val onArrival = refresh match {
          case ShopRefresh.World => bought.flatMap(_.arrivalStock).fold(full)(_.max(1).min(full))
          case ShopRefresh.Reopen | ShopRefresh.Click => full
        }
        val left = bought.filter(_ => refresh != ShopRefresh.Click).fold(onArrival) { buy =>
          val bundle = ShopPricing.smallestBundle(line.pricing)
          val each = buy.perRefresh.fold(onArrival)(n => (n / bundle).max(1).min(onArrival))
          val last = ShopPricing.quote(line, buy.quantity, buy.perRefresh, buy.arrivalStock, refresh)
            .batches.lastOption.fold(0)(batch => (batch.quantity - 1) / bundle + 1)
          if (last >= each) onArrival else onArrival - last
        }
        Shelf(Some(left), sold = full - left)
    }
}

/** A purchase that's being put together, before it's added to a step
  *
  * @param amount how many of the item to buy, on top of any that the step already buys
  * @param perRefresh the most to buy each time the shop is full, or None for all that it holds
  * @param arrivalStock the stock when the player gets to the shop, or None if it's full
  * @param existing the step's purchase that this adds to, if it adds to one. The shop is asked for the
  *                 whole amount, so what's added can change what the rest costs.
  */
final case class PurchaseDraft(
  shop: Shop.ID,
  line: ShopLine,
  refresh: ShopRefresh,
  amount: Int,
  perRefresh: Option[Int],
  arrivalStock: Option[Int],
  existing: Option[BuyFromShop]
) {
  /** How many are bought at once, for something that's sold in bundles */
  val bundle: Int = ShopPricing.smallestBundle(line.pricing)

  /** The amount, rounded up to one that the shop sells */
  val wholeAmount: Int = {
    val whole = ((amount.toLong - 1) / bundle + 1) * bundle
    if (whole > Int.MaxValue) Int.MaxValue / bundle * bundle else whole.toInt
  }

  val total: Int =
    existing.fold(0L)(_.quantity.toLong).+(amount).min(Int.MaxValue).toInt

  /** The splits to choose between, from the fewest refreshes to the cheapest. It's empty where the shop
    * never runs out, as then there's nothing to choose. */
  val splits: List[PurchaseSplits.Split] =
    PurchaseSplits.suggested(line, total, arrivalStock, refresh)

  /** The most of the item that it's any use to buy each time */
  private val mostEach: Option[Int] =
    splits.headOption.map(_.perRefresh)

  /** How many are bought each time, given what there is to choose between */
  val each: Option[Int] =
    mostEach.map(most => perRefresh.fold(most)(limit =>
      // A click only buys what one of the game's buttons does
      if (refresh == ShopRefresh.Click) splits.map(_.perRefresh).find(_ <= limit).getOrElse(splits.last.perRefresh)
      else ((limit / bundle).max(1) * bundle).min(most)
    ))

  /** Whether the player can type an amount of their own to buy each time */
  val takesOwnSplit: Boolean =
    refresh != ShopRefresh.Click && mostEach.exists(_ > bundle)

  /** Sets how many to buy each time. As many as possible isn't tied to a number, so it stays that way
    * if the amount changes. */
  def buyingEach(n: Int): PurchaseDraft =
    copy(perRefresh = Option.when(!mostEach.exists(n >= _))(n))

  /** Sets the stock on arrival, where a full shop isn't tied to a number either */
  def arrivingAt(stock: Int): PurchaseDraft =
    copy(arrivalStock = Option.when(!line.stock.exists(stock >= _))(stock.max(1)))

  def quote(each: Int): ShopPricing.Quote =
    ShopPricing.quote(line, total, Some(each), arrivalStock, refresh)

  val effect: BuyFromShop =
    BuyFromShop(shop, line.item, total, perRefresh, arrivalStock)

  val quote: ShopPricing.Quote =
    ShopPricing.quote(line, total, perRefresh, arrivalStock, refresh)

  /** What's paid beyond what the step's existing purchase already takes. It's negative for a currency
    * that a cheaper split saves. */
  private def extraCosts(purchases: Purchases): Map[Item.ID, Long] = {
    val before = existing.fold(Map.empty[Item.ID, Long])(purchases.itemCosts)
    val after = purchases.itemCosts(effect)
    (before.keySet ++ after.keySet).map(item => item -> (after.getOrElse(item, 0L) - before.getOrElse(item, 0L))).toMap
  }

  /** How many of the amount there's room for, or None if there's room for all of them
    *
    * @param player the player after the step's effects, with any existing purchase
    */
  def room(player: Player, purchases: Purchases, items: Item.ID => Item): Option[Int] =
    Option.unless(fits(player, purchases, items))(
      (bundle to amount.min(Depository.Kind.Inventory.capacity) by bundle)
        .findLast(n => copy(amount = n).fits(player, purchases, items))
        .getOrElse(0)
    )

  private def fits(player: Player, purchases: Purchases, items: Item.ID => Item): Boolean = {
    val inventory = Depository.Kind.Inventory
    val paid = extraCosts(purchases).foldLeft(player) { case (player, (item, cost)) =>
      ItemEffects.change(player, inventory, item, noted = false, -cost.min(held(player, item)).max(-Int.MaxValue).toInt)
    }
    ItemEffects.room(items(line.item), noted = false, inventory, paid, items).forall(_ >= amount)
  }

  private def held(player: Player, item: Item.ID): Long =
    player.get(Depository.Kind.Inventory).count(item, noted = false)
}
