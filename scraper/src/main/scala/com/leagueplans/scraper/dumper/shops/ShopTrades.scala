package com.leagueplans.scraper.dumper.shops

import com.leagueplans.scraper.wiki.model.{ShopOwner, ShopTrade}

private[shops] object ShopTrades {
  /** Things made from another item that's handed over with the payment, rather than bought with it */
  private val madeFromAnother = Set("forestry hat", "forestry top", "forestry legs", "forestry boots")

  def isMadeFromAnother(item: String): Boolean =
    madeFromAnother.contains(item.toLowerCase)

  /** The trades that can be made at each shop, by the title of its page. A trade can name the shop
    * itself, or whoever runs it. */
  def byShop(trades: List[ShopTrade], shops: List[String], owners: List[ShopOwner]): Map[String, List[ShopTrade]] = {
    val byName = shops.distinct.groupBy(_.toLowerCase)
    val byOwner =
      owners
        .filter(shop => byName.contains(shop.page.toLowerCase))
        .flatMap(shop => shop.owners.map(_.toLowerCase -> shop.page))
        .groupMap(_._1)(_._2)

    trades
      .flatMap { trade =>
        val places = trade.facilities.map(_.toLowerCase)
        places.flatMap(place => byName.get(place).orElse(byOwner.get(place))).flatten.distinct.map(_ -> trade)
      }
      .groupMap(_._1)(_._2)
  }
}
