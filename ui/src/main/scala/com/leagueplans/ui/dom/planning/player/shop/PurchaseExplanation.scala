package com.leagueplans.ui.dom.planning.player.shop

import com.leagueplans.common.model.ShopLine.Pricing
import com.leagueplans.common.model.{ShopLine, ShopPricing, ShopRefresh}
import com.leagueplans.ui.model.player.Cache
import com.leagueplans.uicommon.utils.scala.IntOps.withCommas

/** How the cost of a purchase is worked out, in sentences */
object PurchaseExplanation {
  def apply(line: ShopLine, arrivalStock: Option[Int], refresh: ShopRefresh, cache: Cache): List[String] =
    (line.pricing, line.stock) match {
      case (rising: Pricing.Rising, Some(stock)) if rising.rise > 0 =>
        val full = stock.max(1)
        def price(sold: Int): String =
          ShopText.price(rising.currency, ShopPricing.unitPrice(rising, sold), cache)
        val same = sameAtFirst(rising, full)
        val first =
          if (same <= 1) s"The first costs ${price(0)} when the shop is full."
          else s"Prices are rounded down, so the first ${same.withCommas} from a full shop are ${price(0)} each."
        val arrival = arrivalStock.filter(_ < full && refresh == ShopRefresh.World).map(stock =>
          s"With ${stock.withCommas} of ${full.withCommas} left when you arrive, the first costs ${price(full - stock)}."
        )

        List(s"Each item bought adds ${ShopText.percent(rising.rise)}% of the item's value to the price.", first) ++
          arrival :+
          s"${restocking(refresh)}, which takes the price back to ${price(full - arrivalStock.filter(_ => refresh == ShopRefresh.World).getOrElse(full))}."

      case (_, Some(stock)) =>
        List(
          "The price never changes, however many you buy.",
          s"The shop holds ${stock.max(1).withCommas} at a time. ${restocking(refresh)}."
        )

      case (_, None) =>
        List("The shop never runs out of this item, so the price never changes.")
    }

  /** How many items cost as little as the first, as prices are rounded down */
  private[shop] def sameAtFirst(pricing: Pricing.Rising, stock: Int): Int = {
    val first = ShopPricing.unitPrice(pricing, alreadySold = 0)
    // Prices only rise, so this halves what's left to look through each time
    var (same, dearer) = (0, stock)
    while (dearer - same > 1) {
      val middle = same + (dearer - same) / 2
      if (ShopPricing.unitPrice(pricing, middle) == first) same = middle else dearer = middle
    }
    same + 1
  }

  private def restocking(refresh: ShopRefresh): String =
    refresh match {
      case ShopRefresh.World => "Hopping worlds restocks the shop"
      case ShopRefresh.Reopen => "Reopening the shop restocks everything"
      case ShopRefresh.Click => "Every click restocks the shop"
    }
}
