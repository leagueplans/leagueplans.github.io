package com.leagueplans.scrapeapplier.shops

import cats.data.NonEmptyList
import com.leagueplans.common.model.ShopLine.{Cost, Offer, Pricing}
import com.leagueplans.common.model.{Item, ScrapedShop, Shop, ShopCurrency, ShopLine, ShopMode}

/** The smallest shops that tests can use */
object ShopSamples {
  val coins: ShopCurrency = ShopCurrency.OfItem(Item.ID(1))

  def fixed(offers: (Int, Int)*): Pricing =
    Pricing.Fixed(NonEmptyList.fromListUnsafe(
      offers.toList.map((size, coins) => Offer(size, List(Cost(this.coins, coins))))
    ))

  val rising: Pricing = Pricing.Rising(coins, value = 6, markup = 1300, rise = 30)

  def line(item: Int, pricing: Pricing = fixed(1 -> 5), modes: Set[ShopMode] = Set.empty): ShopLine =
    ShopLine(Item.ID(item), pricing, stock = Some(5), restockTicks = Some(100), modes, label = None)

  def scraped(pageID: Int, label: Option[String], lines: ShopLine*): ScrapedShop =
    ScrapedShop(pageID, s"Shop $pageID", label, List.empty, List.empty, omittedTrades = 0, lines.toVector)

  def shop(id: Int, pageID: Int, label: Option[String], lines: ShopLine*): Shop =
    scraped(pageID, label, lines*).toShop(Shop.ID(id))
}
