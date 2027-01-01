package com.leagueplans.common.model

import cats.data.NonEmptyList
import com.leagueplans.common.model.ShopLine.{Offer, Pricing}

import scala.annotation.tailrec

/** Works out what buying from a shop costs, following the wiki's
  * [[https://oldschool.runescape.wiki/w/Shop#Pricing shop article]].
  *
  * A purchase is split into batches, with the shop restocking between them. A price that rises
  * does so over a batch, then starts again.
  */
object ShopPricing {
  /** An amount in each currency */
  type Total = Map[ShopCurrency, Long]

  /** Batches of a purchase that are all alike.
    *
    * @param quantity how many of the item each gives
    * @param cost what each costs
    * @param times how many of them there are
    */
  final case class Batches(quantity: Int, cost: Total, times: Int)

  /** @param batches how the purchase splits up, in the order that they're bought. Something that
    *                never runs out is bought in a single batch. */
  final case class Quote(batches: List[Batches]) {
    val total: Total =
      batches
        .flatMap(batch => batch.cost.view.mapValues(_ * batch.times))
        .groupMapReduce(_._1)(_._2)(_ + _)

    /** How many worlds, openings of the shop, or clicks it takes */
    val times: Int =
      batches.map(_.times).sum
  }

  /** The most that a price rises, in tenths of a percent of the item's value */
  private val maxRise = 5000L
  /** 100%, in tenths of a percent */
  private val whole = 1000L
  /** How many the game's buttons buy, from the most */
  private val buttons = List(50, 10, 5, 1)

  /** @param quantity how many of the item to buy. For one that's only sold in bundles, an amount
    *                 that isn't a whole number of them costs as much as the next that is.
    * @param perRefresh the most of the item to buy each time the shop is full, or None to buy all
    *                   that it holds
    * @param arrivalStock the stock when the player gets to the shop in each world, or None if it's
    *                     full. It only counts if changing world is what refreshes the stock.
    */
  def quote(
    line: ShopLine,
    quantity: Int,
    perRefresh: Option[Int],
    arrivalStock: Option[Int],
    refresh: ShopRefresh
  ): Quote =
    if (quantity <= 0)
      Quote(List.empty)
    else
      line.stock match {
        case None =>
          Quote(List(Batches(quantity, batchCost(line.pricing, alreadySold = 0, quantity), times = 1)))

        case Some(stock) =>
          val full = stock.max(1)
          val onArrival = refresh match {
            case ShopRefresh.World => arrivalStock.fold(full)(_.max(1).min(full))
            case ShopRefresh.Reopen | ShopRefresh.Click => full
          }
          val bundle = smallestBundle(line.pricing)
          val perBatch = perRefresh.fold(onArrival)(n => (n / bundle).max(1).min(onArrival))
          val wanted = (quantity - 1) / bundle + 1

          val sizes = refresh match {
            case ShopRefresh.World | ShopRefresh.Reopen => List(perBatch, wanted % perBatch)
            case ShopRefresh.Click => clicks(full, perBatch)
          }

          Quote(
            inItems(split(wanted, sizes), bundle, quantity).map((items, times) =>
              Batches(items, batchCost(line.pricing, full - onArrival, items), times)
            )
          )
      }

  /** What the next of an item costs, in a batch that a player has already bought some of */
  def unitPrice(pricing: Pricing.Rising, alreadySold: Int): Long =
    if (alreadySold <= 0)
      firstPrice(pricing)
    else
      (pricing.value.toLong * (pricing.markup + pricing.rise.toLong * alreadySold) / whole)
        .min(cap(pricing))
        .max(1)

  /** What each button that's worth using gives, from the most. A button gives all that the shop
    * holds if that's less than it asks for. */
  private def clicks(stock: Int, most: Int): List[Int] =
    buttons.map(_.min(stock)).filter(_ <= most).distinct

  /** Splits an amount into as many as fit of each size in turn, as pairs of a size and a count */
  private def split(amount: Int, sizes: List[Int]): List[(Int, Int)] =
    sizes
      .filter(_ > 0)
      .foldLeft((List.empty[(Int, Int)], amount)) { case ((split, left), size) =>
        ((size, left / size) :: split, left % size)
      }
      ._1
      .reverse
      .filter((_, times) => times > 0)

  /** Turns a split of bundles into one of items. The last batch gives fewer if the bundles come to
    * more than was asked for. */
  private def inItems(split: List[(Int, Int)], bundle: Int, quantity: Int): List[(Int, Int)] = {
    val items = split.map((bundles, times) => (bundles.toLong * bundle, times))
    val excess = items.map(_ * _).sum - quantity
    val (last, times) = items.last
    val shortened =
      if (excess == 0) items
      else items.init ++ List((last, times - 1), (last - excess, 1)).filter((_, times) => times > 0)

    shortened.map((n, times) => (n.toInt, times))
  }

  /** The fewest of an item that can be bought. More are bought in multiples of this. */
  def smallestBundle(pricing: Pricing): Int =
    pricing match {
      case Pricing.Fixed(offers) => offers.map(_.size).toList.min.max(1)
      case _: Pricing.Rising => 1
    }

  private def batchCost(pricing: Pricing, alreadySold: Int, quantity: Int): Total =
    pricing match {
      case Pricing.Fixed(offers) => fixedCost(offers, quantity)
      case rising: Pricing.Rising =>
        Map(rising.currency -> (costFromFull(rising, alreadySold + quantity) - costFromFull(rising, alreadySold)))
    }

  /** Takes the biggest bundle that fits at each step, at its lowest price. What's left once none
    * fits costs as much as the smallest. */
  private def fixedCost(offers: NonEmptyList[Offer], quantity: Int): Total = {
    val cheapest = offers.toList.groupBy(_.size).values.map(_.minBy(_.price.map(_.amount.toLong).sum)).toList
    val sizes = cheapest.sortBy(-_.size)
    val (bought, left) =
      sizes.foldLeft((List.empty[(Offer, Int)], quantity)) { case ((bought, left), offer) =>
        ((offer, left / offer.size) :: bought, left % offer.size)
      }
    val all = if (left > 0) (sizes.last, 1) :: bought else bought

    all
      .flatMap((offer, times) => offer.price.map(cost => cost.currency -> cost.amount.toLong * times))
      .groupMapReduce(_._1)(_._2)(_ + _)
      .filter((_, amount) => amount > 0)
  }

  private def firstPrice(pricing: Pricing.Rising): Long =
    (pricing.value.toLong * pricing.markup / whole).max(1)

  private def cap(pricing: Pricing.Rising): Long =
    pricing.value.toLong * (pricing.markup + maxRise) / whole

  /** What the first `n` items from a full shop cost. It's the sum of [[unitPrice]] for each, without
    * working them all out, as a plan can repeat a purchase of thousands thousands of times. */
  private def costFromFull(pricing: Pricing.Rising, n: Long): Long = {
    // Between its bounds, the price of an item is (slope * alreadySold + start) / whole, rounded down
    val slope = pricing.value.toLong * pricing.rise
    val start = pricing.value.toLong * pricing.markup
    val first = firstPrice(pricing)

    if (n <= 0)
      0
    else if (slope <= 0)
      first * n
    else {
      /** How many are sold before the price is at least this much */
      def soldBefore(price: Long): Long =
        if (start >= price * whole) 0 else (price * whole - start + slope - 1) / slope

      val most = cap(pricing)
      val risesFrom = soldBefore(1).max(1).min(n)
      val cappedFrom = soldBefore(most).max(risesFrom).min(n)

      first +
        (risesFrom - 1) +
        floorSum(cappedFrom - risesFrom, whole, slope, start + slope * risesFrom) +
        (n - cappedFrom) * most.max(1)
    }
  }

  /** The sum of (a * i + b) / m, each rounded down, for i from 0 until n. Neither a nor b can be
    * negative. It takes a handful of steps however large n is, as Euclid's algorithm does. */
  @tailrec
  private def floorSum(n: Long, m: Long, a: Long, b: Long, sum: Long = 0): Long =
    if (n <= 0)
      sum
    else {
      val total = sum + n * (n - 1) / 2 * (a / m) + n * (b / m)
      val rest = (a % m) * n + b % m
      if (rest < m) total else floorSum(rest / m, a % m, m, rest % m, total)
    }
}
