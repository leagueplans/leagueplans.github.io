package com.leagueplans.scrapeapplier.shops

import com.leagueplans.common.model.ShopLine.{Cost, Offer, Pricing}
import com.leagueplans.common.model.{AcceptedShops, Shop, ShopLine}

/** Checks that the accepted shops won't break saved plans, or charge something silly. They're mostly
  * for edits made by hand. */
object ShopChecks {
  def problems(accepted: AcceptedShops): List[String] = {
    val ids = accepted.shops.map(_.id).toSet
    val retired = accepted.retired.toList.sortBy((id, _) => id: Int)

    List(
      repeated(accepted.shops)(_.id: Int).map(id => s"Several shops have the ID $id"),
      (ids ++ accepted.retired.keySet).toList.map(id => id: Int).sorted.filter(_ >= accepted.nextID).map(id =>
        s"Shop $id has an ID that's still to be given out, as the next is ${accepted.nextID}"
      ),
      retired.collect { case (id, _) if ids.contains(id) => s"Shop $id is retired, but is still listed" },
      retired.collect { case (id, Some(into)) if !ids.contains(into) =>
        s"Shop $id was replaced by shop $into, which isn't listed"
      },
      accepted.shops.toList.flatMap(problemsWith)
    ).flatten
  }

  private def problemsWith(shop: Shop): List[String] = {
    val twice = repeated(for (line <- shop.lines; mode <- terms(line)) yield (line.item: Int, mode))(identity)
    twice.map((item, _) => s"Shop ${shop.id} sells item $item on two sets of terms at once").distinct ++
      shop.lines.toList.filterNot(line => isSensible(line.pricing)).map(line =>
        s"Shop ${shop.id} has a price or an amount below 1 for item ${line.item}"
      ) ++
      shop.lines.toList.filter(_.stock.exists(_ < 1)).map(line =>
        s"Shop ${shop.id} never has any of item ${line.item} in stock"
      )
  }

  /** The terms for a game mode replace those for every mode, so they can be there together */
  private def terms(line: ShopLine): Set[Option[String]] =
    if (line.modes.isEmpty) Set(None) else line.modes.map(mode => Some(mode.wikiLabel))

  private def isSensible(pricing: Pricing): Boolean =
    pricing match {
      case Pricing.Fixed(offers) =>
        offers.forall { case Offer(size, price) => size > 0 && price.forall { case Cost(_, amount) => amount > 0 } }
      case Pricing.Rising(_, value, markup, rise) =>
        value >= 0 && markup >= 0 && rise >= 0
    }

  private def repeated[T, K : Ordering](values: Iterable[T])(key: T => K): List[K] =
    values.groupBy(key).toList.collect { case (key, same) if same.sizeIs > 1 => key }.sorted
}
