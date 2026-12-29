package com.leagueplans.appdatabuilder

import cats.syntax.traverse.toTraverseOps
import com.leagueplans.common.model.AcceptedItems.Retirement
import com.leagueplans.common.model.ShopLine.{Cost, Pricing}
import com.leagueplans.common.model.{AcceptedItems, AcceptedShops, Item, Shop, ShopCurrency, ShopLine}

/** Brings the accepted shops into line with the accepted items.
  *
  * Shops are scraped after items, but someone can retire an item without scraping the shops again.
  */
object AppShops {
  /** @return what's wrong with the shops, if any of them can't be used */
  def from(shops: AcceptedShops, items: AcceptedItems): Either[List[String], AcceptedShops] = {
    val updated = shops.shops.map(updateShop(_, items))
    val problems = updated.toList.flatMap(_.left.toSeq).flatten
    Either.cond(problems.isEmpty, shops.copy(shops = updated.flatMap(_.toOption)), problems)
  }

  private enum Fate {
    case Now(item: Item.ID)
    case Gone
    case Unknown
  }

  private def updateShop(shop: Shop, items: AcceptedItems): Either[List[String], Shop] = {
    val accepted = items.items.map((_, id, _) => id).toSet

    def fate(item: Item.ID): Fate =
      if (accepted.contains(item)) Fate.Now(item)
      else items.retired.get(item) match {
        case Some(Retirement.MergedInto(into)) => if (accepted.contains(into)) Fate.Now(into) else Fate.Gone
        case Some(_: Retirement.Gone) => Fate.Gone
        case None => Fate.Unknown
      }

    def updateCurrency(currency: ShopCurrency, line: ShopLine): Either[String, ShopCurrency] =
      currency match {
        case ShopCurrency.OfItem(item) =>
          fate(item) match {
            case Fate.Now(item) => Right(ShopCurrency.OfItem(item))
            case Fate.Gone => Left(s"Shop ${shop.id} takes item $item for item ${line.item}, but it has gone")
            case Fate.Unknown => Left(s"Shop ${shop.id} takes item $item, which isn't in items.json")
          }
        case points: ShopCurrency.Points => Right(points)
      }

    def updateLine(line: ShopLine): Either[String, Option[ShopLine]] =
      fate(line.item) match {
        case Fate.Gone => Right(None)
        case Fate.Unknown => Left(s"Shop ${shop.id} sells item ${line.item}, which isn't in items.json")
        case Fate.Now(item) =>
          val pricing = line.pricing match {
            case Pricing.Fixed(offers) =>
              offers
                .traverse(offer =>
                  offer.price
                    .traverse(cost => updateCurrency(cost.currency, line).map(Cost(_, cost.amount)))
                    .map(price => offer.copy(price = price))
                )
                .map(Pricing.Fixed(_))
            case rising: Pricing.Rising =>
              updateCurrency(rising.currency, line).map(currency => rising.copy(currency = currency))
          }
          pricing.map(pricing => Some(line.copy(item = item, pricing = pricing)))
      }

    val lines = shop.lines.map(updateLine)
    val problems = lines.toList.flatMap(_.left.toSeq).distinct
    Either.cond(
      problems.isEmpty,
      // Two items that were merged could both have been sold here
      shop.copy(lines = lines.flatMap(_.toOption).flatten.distinctBy(line => (line.item, line.modes))),
      problems
    )
  }
}
