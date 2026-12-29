package com.leagueplans.ui.dom.planning.player.shop

import com.leagueplans.common.model.ShopLine.Pricing
import com.leagueplans.common.model.{Shop, ShopCurrency, ShopLine, ShopPricing, ShopRefresh}
import com.leagueplans.ui.model.plan.Effect.BuyFromShop
import com.leagueplans.ui.model.player.Cache
import com.leagueplans.ui.model.player.item.BankSpace
import com.leagueplans.ui.model.player.shop.{ShopPage, ShopSearch}
import com.leagueplans.uicommon.utils.scala.IntOps.withCommas

/** How shops, their locations, and what they charge are worded */
object ShopText {
  /** @param all everything it sums up, if it leaves something out */
  final case class Locations(text: String, all: Option[List[String]])

  private val mostListed = 3
  private val mostMatchesNamed = 2

  def list(items: Seq[String]): String =
    items match {
      case Seq() => ""
      case Seq(one) => one
      case Seq(first, second) => s"$first and $second"
      case _ => s"${items.init.mkString(", ")}, and ${items.last}"
    }

  def count(n: Int, singular: String): String =
    s"${n.withCommas} $singular${if (n == 1) "" else "s"}"

  /** Where a shop is. A long list is summed up, but names the locations that match a search. */
  def locations(page: ShopPage, query: String = ""): Locations = {
    val names = page.locations.map(_.name).distinct
    val matches = names
      .flatMap(name => ShopSearch.matching(name, query).map(name -> _))
      .sortBy(_._2)
      .map(_._1)
    val region = Option.when(matches.isEmpty)(page.regions.find(ShopSearch.matching(_, query).nonEmpty)).flatten
    val prefix = region.fold("")(region => s"$region · ")

    if (names.sizeIs <= mostListed)
      Locations(prefix + list(names), all = None)
    else {
      val named = matches.take(mostMatchesNamed)
      val rest = names.size - named.size
      val text =
        if (named.isEmpty) s"${names.size} locations"
        else list(named :+ s"$rest other ${if (rest == 1) "location" else "locations"}")
      Locations(prefix + text, Some(matches ++ names.diff(matches)))
    }
  }

  private val secondsPerTick = 0.6
  private val secondsPerDay = 24 * 60 * 60

  /** How often a shop restocks one of an item, to follow "every", such as "4 minutes" */
  def restockTime(ticks: Int): String = {
    val exact = ticks * secondsPerTick
    val total = exact.round
    def unit(n: Long, name: String): Option[String] =
      Option.when(n > 0)(if (n == 1) s"1 $name" else s"${n.withCommas} ${name}s")

    if (total >= 2 * secondsPerDay) unit((exact / secondsPerDay).round, "day").get
    else if (total < 60) {
      val tenths = (exact * 10).round
      if (tenths == 10) "second" else if (tenths % 10 == 0) s"${tenths / 10} seconds" else s"${tenths / 10}.${tenths % 10} seconds"
    } else
      List(unit(total / 3600, "hour"), unit(total % 3600 / 60, "minute"), unit(total % 60, "second")).flatten match {
        // "Every minute", rather than "every 1 minute"
        case List(one) => one.stripPrefix("1 ")
        case several => several.mkString(" ")
      }
  }

  def tableLabel(table: Shop): String =
    table.label.fold("Usual stock")(_.capitalize)

  def stock(line: ShopLine): String =
    line.stock.fold("Unlimited stock")(stock => s"${stock.withCommas} in stock")

  /** What a currency's amount is counted in, such as "35 Slayer points" */
  def price(currency: ShopCurrency, amount: Long, cache: Cache): String =
    currency match {
      case ShopCurrency.OfItem(item) if item == BankSpace.coins => s"${amount.withCommas} gp"
      // No source gives plurals
      case ShopCurrency.OfItem(item) => s"${amount.withCommas} × ${cache.items(item).fullName}"
      case ShopCurrency.Points(_) => s"${amount.withCommas} ${points(currency)}"
    }

  def points(currency: ShopCurrency): String =
    currency match {
      case ShopCurrency.Points("Points") => "points"
      // The wiki's names for these are the minigame's
      case ShopCurrency.Points(name @ ("NMZ" | "Tithe")) => s"$name points"
      case ShopCurrency.Points(name) => name
      case _ => ""
    }

  def total(total: ShopPricing.Total, cache: Cache): String =
    if (total.isEmpty) "Free"
    else inOrder(total).map((currency, amount) => price(currency, amount, cache)).mkString(" + ")

  /** Coins come first, then other items, then points */
  def inOrder(total: ShopPricing.Total): List[(ShopCurrency, Long)] =
    total.toList.sortBy {
      case (ShopCurrency.OfItem(item), _) if item == BankSpace.coins => (0, 0, "")
      case (ShopCurrency.OfItem(item), _) => (1, item: Int, "")
      case (ShopCurrency.Points(name), _) => (2, 0, name)
    }

  /** What happens to a shop's prices as its stock is bought, as a heading and what it is */
  def priceRise(lines: Iterable[ShopLine]): (String, String) =
    lines.collectFirst {
      case ShopLine(_, Pricing.Rising(_, _, _, rise), Some(_), _, _, _) if rise > 0 => rise
    } match {
      case Some(rise) => ("Price rise", s"${percent(rise)}% of item value, per item")
      case None => ("Price", "never changes")
    }

  /** From tenths of a percent */
  def percent(tenths: Int): String =
    BigDecimal(tenths, 1).bigDecimal.stripTrailingZeros.toPlainString

  def restocks(refresh: ShopRefresh): String =
    refresh match {
      case ShopRefresh.World => "when you hop worlds"
      case ShopRefresh.Reopen => "each time you reopen the shop"
      case ShopRefresh.Click => "after every click"
    }

  def fewestTimes(refresh: ShopRefresh): String =
    refresh match {
      case ShopRefresh.World => "Fewest hops"
      case ShopRefresh.Click => "Fewest clicks"
      case ShopRefresh.Reopen => "Least reopening"
    }

  /** How many times the shop is needed, such as "3 worlds" */
  def times(times: Int, refresh: ShopRefresh): String =
    refresh match {
      case ShopRefresh.World => count(times, "world")
      case ShopRefresh.Click => count(times, "click")
      case ShopRefresh.Reopen => if (times == 1) "opened once" else s"opened ${times.withCommas} times"
    }

  /** The heading over how many are bought each time the shop is full */
  def eachHeading(refresh: ShopRefresh): String =
    refresh match {
      case ShopRefresh.World => "Per world"
      case ShopRefresh.Click => "Per click"
      case ShopRefresh.Reopen => "Each time"
    }

  /** The heading over how many times the shop is needed */
  def timesHeading(refresh: ShopRefresh): String =
    refresh match {
      case ShopRefresh.World => "Worlds"
      case ShopRefresh.Click => "Clicks"
      case ShopRefresh.Reopen => "Times opened"
    }

  /** To follow an amount, such as "5 per world" */
  def eachTime(refresh: ShopRefresh): String =
    refresh match {
      case ShopRefresh.World => "per world"
      case ShopRefresh.Click => "per click"
      case ShopRefresh.Reopen => "each time"
    }

  private val mostClicksListed = 6

  /** How a purchase that doesn't split up evenly does, such as "last has 2" */
  def uneven(quote: ShopPricing.Quote, refresh: ShopRefresh): Option[String] =
    Option.when(quote.batches.sizeIs > 1)(
      refresh match {
        case ShopRefresh.Click if quote.times <= mostClicksListed =>
          quote.batches.flatMap(batch => List.fill(batch.times)(batch.quantity.withCommas)).mkString(", ")
        case ShopRefresh.Click =>
          quote.batches.map(batch =>
            if (batch.times == 1) batch.quantity.withCommas else s"${batch.times.withCommas} × ${batch.quantity.withCommas}"
          ).mkString(", ")
        case _ => s"last has ${quote.batches.last.quantity.withCommas}"
      }
    )

  /** What the player does to buy everything, to follow how many they buy each time, such as "a world,
    * 3 worlds, the last 2" */
  def afterEach(quote: ShopPricing.Quote, refresh: ShopRefresh): String = {
    val times = quote.times
    val last = if (quote.batches.sizeIs > 1) s", the last ${quote.batches.last.quantity.withCommas}" else ""
    refresh match {
      case ShopRefresh.World if times <= 1 => "a world"
      case ShopRefresh.World => s"a world, ${count(times, "world")}$last"
      case ShopRefresh.Reopen if times <= 1 => "each time you open the shop"
      case ShopRefresh.Reopen => s"a time, opened ${times.withCommas} times$last"
      case ShopRefresh.Click => s"a click, ${count(times, "click")}$last"
    }
  }

  /** The clicks that buy everything, such as "In 4 clicks: 5, 5, 1, and 1" */
  def clicks(quote: ShopPricing.Quote): String = {
    val in = s"In ${count(quote.times, "click")}"
    quote.batches match {
      case Nil => in
      case _ if quote.times == 1 => in
      case List(all) => s"$in of ${all.quantity.withCommas}"
      case batches if quote.times <= mostClicksListed =>
        s"$in: ${list(batches.flatMap(batch => List.fill(batch.times)(batch.quantity.withCommas)))}"
      case batches =>
        s"$in: ${list(batches.map(batch => if (batch.times == 1) batch.quantity.withCommas else s"${batch.times.withCommas} × ${batch.quantity.withCommas}"))}"
    }
  }

  /** What tells apart two purchases of the same thing, such as "5 a world" */
  def splitChoice(purchase: BuyFromShop, quote: ShopPricing.Quote, refresh: ShopRefresh): String = {
    val each = quote.batches.headOption.fold(0)(_.quantity).withCommas
    refresh match {
      case ShopRefresh.World =>
        s"$each a world${purchase.arrivalStock.fold("")(stock => s", ${stock.withCommas} in stock on arrival")}"
      case ShopRefresh.Reopen => s"$each each time"
      case ShopRefresh.Click => s"in ${count(quote.times, "click")}"
    }
  }

  /** Why an amount can't be carried, and how else to buy all of it
    *
    * @param room how many of the amount there's room for
    */
  def noRoom(amount: Int, room: Int): String =
    if (room <= 0) "Your inventory is full. Make room before buying this."
    else {
      val advice =
        if (amount <= 2L * room) s"bank the first ${room.withCommas}, then buy the rest in another step"
        else s"use a step that buys ${room.withCommas} and banks ${if (room == 1) "the item" else "them"}, and repeat it"
      s"Your inventory has room for ${room.withCommas} of these ${amount.withCommas}. To buy them all, $advice."
    }

  def omittedTrades(n: Int): String =
    if (n == 1) "1 more trade isn't in the app yet" else s"${n.withCommas} more trades aren't in the app yet"
}
