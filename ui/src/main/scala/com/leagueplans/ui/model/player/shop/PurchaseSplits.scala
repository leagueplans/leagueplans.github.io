package com.leagueplans.ui.model.player.shop

import com.leagueplans.common.model.ShopLine.Pricing
import com.leagueplans.common.model.{ShopCurrency, ShopLine, ShopPricing, ShopRefresh}

/** The ways to split a purchase up, buying some each time the shop is full, and how they compare */
object PurchaseSplits {
  /** @param perRefresh how many to buy each time the shop is full */
  final case class Split(perRefresh: Int, quote: ShopPricing.Quote)

  private val roundAmounts = List(500, 250, 100, 50, 25, 10, 5, 1)
  /** What the game's buttons buy */
  private val clickAmounts = List(50, 10, 5, 1)
  private val mostSuggested = 4

  /** The currency that varies with how a purchase is split up, or the main one of a fixed price */
  def mainCurrency(line: ShopLine): Option[ShopCurrency] =
    line.pricing match {
      case Pricing.Rising(currency, _, _, _) => Some(currency)
      case Pricing.Fixed(offers) => offers.head.price.headOption.map(_.currency)
    }

  /** Whether how it's split up can make a difference. It can't if the shop never runs out, as then
    * nothing makes the price rise either. */
  def canMatter(line: ShopLine): Boolean =
    line.stock.nonEmpty

  /** The most that can be bought before the shop needs to be full again */
  def most(line: ShopLine, arrivalStock: Option[Int], refresh: ShopRefresh): Option[Int] =
    line.stock.map { stock =>
      val full = stock.max(1)
      val available = refresh match {
        case ShopRefresh.World => arrivalStock.fold(full)(_.max(1).min(full))
        case ShopRefresh.Reopen => full
        case ShopRefresh.Click => full.min(clickAmounts.max)
      }
      val bundle = ShopPricing.smallestBundle(line.pricing).toLong
      (available * bundle).min(Int.MaxValue).toInt
    }

  /** Splits worth suggesting, from the fewest refreshes to the cheapest. Each costs less than the one
    * before, as otherwise there's no reason to pick it. If there are too many, the cheapest is kept
    * along with the quickest. */
  def suggested(line: ShopLine, quantity: Int, arrivalStock: Option[Int], refresh: ShopRefresh): List[Split] = {
    val splits = worthwhile(line, quantity, arrivalStock, refresh)
    if (splits.sizeIs > mostSuggested) splits.take(mostSuggested - 1) :+ splits.last else splits
  }

  private def worthwhile(line: ShopLine, quantity: Int, arrivalStock: Option[Int], refresh: ShopRefresh): List[Split] =
    most(line, arrivalStock, refresh).toList.flatMap { most =>
      val bundle = ShopPricing.smallestBundle(line.pricing)
      val currency = mainCurrency(line)
      val amounts = if (refresh == ShopRefresh.Click) clickAmounts else roundAmounts
      (most :: amounts.map(amount => (amount.toLong * bundle).min(Int.MaxValue).toInt))
        .filter(_ <= most)
        .flatMap(amount =>
          // A click can't buy some other amount, so one that buys too many is no use
          if (refresh == ShopRefresh.Click) Option.when(amount <= quantity.max(bundle))(amount)
          // Buying more at a time than are wanted is the same as buying what's wanted
          else Some(amount.min(quantity.max(bundle)))
        )
        .distinct
        .sorted(using Ordering.Int.reverse)
        .map(amount => Split(amount, ShopPricing.quote(line, quantity, Some(amount), arrivalStock, refresh)))
        .foldLeft(List.empty[Split]) { (kept, split) =>
          def cost(split: Split) = currency.flatMap(split.quote.total.get).getOrElse(0L)
          if (kept.headOption.forall(last => cost(split) < cost(last))) split :: kept else kept
        }
        .reverse
    }
}
