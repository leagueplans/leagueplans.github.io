package com.leagueplans.scraper.dumper.shops

import cats.data.NonEmptyList
import com.leagueplans.common.model.ShopLine.{Cost, Offer, Pricing}
import com.leagueplans.common.model.ShopScrape.Finding
import com.leagueplans.common.model.{ScrapedShop, Shop, ShopCurrency, ShopLine, ShopMode, ShopOverrides, ShopPricing, ShopScrape}
import com.leagueplans.scraper.maps.MapSheets
import com.leagueplans.scraper.wiki.decoder.shops.PlaceNameDecoder
import com.leagueplans.scraper.wiki.model.{ShopPage, ShopTrade, StorelineRow}
import com.leagueplans.scraper.wiki.model.StorelineRow.Stock

import scala.collection.mutable

object ShopAssembler {
  /** What the wiki gives as the currency of things that are free */
  private val free = "None"

  private val bundleAfterName = """.*\(x([\d,]+)\)""".r
  private val bundleBeforeName = """([\d,]+) × .*""".r

  /** The currency that marks out an ordinary shop */
  private val coins = "Coins"

  /** What's known about the shops besides their stock, by the titles of their pages
    *
    * @param gardeners the pages of the gardeners who look after crops
    * @param equipment what can be worn, by the [[ItemMatcher.Infobox.fullName]] of its infobox
    * @param trades what can be made at each shop, some of which is how the shop sells it
    */
  final case class Details(
    pageIDs: Map[String, Int],
    pages: Map[String, ShopPage],
    gardeners: Set[String],
    equipment: Map[String, ShopKinds.Equipment],
    trades: Map[String, List[ShopTrade]]
  )

  def assemble(
    rows: List[StorelineRow],
    details: Details,
    items: ItemMatcher,
    overrides: ShopOverrides,
    sheets: MapSheets
  ): ShopScrape =
    new ShopAssembler(details, items, ShopOverrider(overrides), sheets, spellings(rows.map(_.currency))).assemble(rows)

  /** The commonest way that each name is capitalised, by the name in lower case */
  private def spellings(names: List[String]): Map[String, String] =
    names.groupBy(_.toLowerCase).view.mapValues(same =>
      same.groupBy(identity).toList.maxBy((name, uses) => (uses.size, name))._1
    ).toMap

  /** How many of an item each purchase gives, which the wiki only says as part of the item's name */
  private def bundleSize(displayName: String): Int =
    (displayName match {
      case bundleAfterName(size) => size.replace(",", "").toIntOption
      case bundleBeforeName(size) => size.replace(",", "").toIntOption
      case _ => None
    }).filter(_ > 0).getOrElse(1)

  /** Ignores case and punctuation in a shop's label, as editors sometimes change only those, such as
    * from "Ring of charos" to "Ring of Charos" */
  private def simplified(label: String): String =
    label.toLowerCase.filter(_.isLetterOrDigit)

  private val modes: Map[String, ShopMode] =
    ShopMode.values.map(mode => simplified(mode.wikiLabel) -> mode).toMap
}

/** Turns the wiki's list of what shops sell into [[ScrapedShop]]s, noting what a person should check.
  *
  * Trades that aren't sales, such as what a shop buys, are left out.
  */
private final class ShopAssembler(
  details: ShopAssembler.Details,
  items: ItemMatcher,
  overrides: ShopOverrider,
  sheets: MapSheets,
  currencies: Map[String, String]
) {
  import ShopAssembler.*

  private val findings = mutable.LinkedHashMap.empty[String, mutable.LinkedHashSet[String]]

  private def note(title: String, entry: String): Unit =
    findings.getOrElseUpdate(title, mutable.LinkedHashSet.empty).add(entry): Unit

  def assemble(rows: List[StorelineRow]): ShopScrape = {
    val shops =
      overrides.rows(rows)
        .filter(isForSale)
        .groupBy(_.page)
        .toVector
        .sortBy((page, _) => page)
        .flatMap(onPage)

    val (unneeded, used) = overrides.findings
    ShopScrape(
      shops,
      unneeded.toList ++ findings.toList.map((title, entries) => Finding(title, entries.toList.sorted)) ++ used
    )
  }

  private def isForSale(row: StorelineRow): Boolean =
    row.price.nonEmpty && row.stock != Stock.Limited(0)

  private def onPage(page: String, rows: List[StorelineRow]): List[ScrapedShop] =
    details.pageIDs.get(page) match {
      case None =>
        note("Shops without a page, which were left out", page)
        List.empty

      case Some(pageID) =>
        val tables = rows.groupBy(_.label.map(simplified))
        val main = tables.getOrElse(None, List.empty)
        val (forModes, labelled) =
          tables
            .toList
            .collect { case (Some(simple), rows) => (simple, rows) }
            .sortBy(_._1)
            .partition((simple, _) => modes.contains(simple))
        val mainLines = toLines(main)
        val sold = mainLines.map(_.item).toSet

        // A table that shares nothing with the main one has more of what the shop sells, rather than
        // the same things on other terms
        val (separate, joined) =
          labelled
            .map((_, rows) => (rows.flatMap(_.label).headOption, rows, toLines(rows)))
            .partition((_, _, lines) => main.isEmpty || lines.exists(line => sold.contains(line.item)))
        val allMainLines =
          mainLines ++
            joined.flatMap((label, _, lines) => lines.map(_.copy(label = label))) ++
            sharedBetweenModes(forModes.flatMap((simple, rows) => toLines(rows).map(_.copy(modes = Set(modes(simple))))))

        separate.foreach((label, _, _) => label.foreach(label =>
          note("Labels that tell stock tables apart. One that's a game mode has to be added to ShopMode.", label)
        ))
        joined.foreach((label, _, lines) => label.foreach(label =>
          note("Labelled tables that were joined to the shop's main one", s"$page: $label (${lines.size} items)")
        ))

        val omittedTrades = tradesAt(page).count(trade => !rows.exists(isPrice(trade, _)))
        val mainRows = main ++ joined.flatMap(_._2) ++ forModes.flatMap(_._2)
        ((None, mainRows, allMainLines) :: separate)
          .filter((_, _, lines) => lines.nonEmpty)
          .map((label, rows, lines) =>
            ScrapedShop(
              pageID,
              page,
              label,
              overrides.kinds(page, label, kinds(page, rows)),
              locations(page, rows),
              omittedTrades,
              lines.sortBy(line => (line.item: Int, line.modes.map(_.wikiLabel).toList.sorted.mkString))
            )
          )
    }

  private def sharedBetweenModes(lines: List[ShopLine]): List[ShopLine] =
    lines.groupMapReduce(_.copy(modes = Set.empty))(_.modes)(_ ++ _).toList.map((line, modes) => line.copy(modes = modes))

  private def kinds(page: String, rows: List[StorelineRow]): List[String] = {
    details.pages.get(page).flatMap(_.icon).filter(ShopKinds.isUnknown).foreach(icon =>
      note("Map icons that don't say what kind of shop they're for. Add them to ShopKinds.", s"$icon ($page)")
    )

    val prices = rows.filter(row => row.price.exists(_ > 0))
    val recognised = rows.flatMap(row => items.find(row.item))
    ShopKinds.of(
      details.pages.get(page),
      details.gardeners.contains(page),
      ShopKinds.Stock(
        rows.map(_.displayName),
        recognised.size,
        recognised.flatMap(found => details.equipment.get(found.infobox)),
        takesCoins = prices.exists(_.currency.equalsIgnoreCase(coins)),
        takesAnything = prices.nonEmpty
      )
    )
  }

  private def locations(page: String, rows: List[StorelineRow]): List[Shop.Location] = {
    val places =
      rows.flatMap(_.places).distinct
        .flatMap((wikitext, regions) => PlaceNameDecoder.decode(wikitext).map(_ -> regions))
        .distinctBy((name, _) => name)

    val locations =
      places
        .zip(points(page, places.map((name, _) => name), rows.flatMap(_.shopVersions).distinct))
        .map { case ((name, regions), point) => location(page, name, Regions.listed(regions), point) }

    if (locations.forall(_.point.isEmpty))
      note("Shops that aren't on the map", page)
    locations
  }

  /** @param regions those that the wiki says it could be in */
  private def location(page: String, name: String, regions: List[String], point: Option[Shop.Point]): Shop.Location = {
    if (PlaceNameDecoder.hasFormatting(name))
      note("Places that still have formatting in them", s"$page: $name")

    val scraped = Shop.Location(name, regions.headOption, point)
    val location = overrides.location(scraped)
    if (location.region.isEmpty)
      note("Places without a region. Add them to overrides.json.", s"$name ($page)")
    if (regions.sizeIs > 1 && location.region == scraped.region)
      note(
        "Places that the wiki gives several regions, of which the first was used",
        s"$name ($page): ${regions.mkString(", ")}"
      )
    location
  }

  /** Where each of a shop's places is. The wiki lists places and maps separately, so unless the maps are
    * named, they can only be paired if there are as many of each. */
  private def points(page: String, places: List[String], shopVersions: List[String]): List[Option[Shop.Point]] = {
    val points =
      pins(page, places, shopVersions).map { pin =>
        val inWorld = sheets.toWorld(pin.map)
        if (inWorld.isEmpty)
          note(
            "Maps that show nothing at the shop's point, which was left out",
            s"$page: ${pin.map.x}, ${pin.map.y} on map ${pin.map.mapID.mkString}"
          )
        inWorld.map(map => Shop.Point(map.x, map.y, map.plane))
      }

    if (points.size == places.size)
      points
    else {
      if (points.sizeIs > 1)
        note("Shops with a different number of places and maps, of which only the first were paired", s"$page: ${places.size} and ${points.size}")
      points.headOption.flatten :: List.fill(places.size - 1)(None)
    }
  }

  /** The maps to use for a shop. A shopkeeper who moves, such as after a quest, has one for each version
    * of their infobox, and only some of the versions may sell the shop's stock. */
  private def pins(page: String, places: List[String], shopVersions: List[String]): List[ShopPage.Pin] = {
    val onPage = details.pages.get(page).toList.flatMap(_.pins)
    val selling = shopVersions.flatMap(version => onPage.filter(_.shopVersion.contains(version)))
    val candidates = if (selling.nonEmpty) selling else onPage
    val named = places.flatMap(name => candidates.find(_.place.exists(_.equalsIgnoreCase(name))))

    if (named.nonEmpty && named.size == places.size)
      named
    else if (places.sizeIs != 1)
      candidates
    else {
      val different = candidates.distinctBy(_.map)
      if (different.sizeIs > 1)
        note(
          "Shops in one place whose page has several maps, of which the first was used. The wiki's shopversion can say which version sells the stock.",
          s"$page: ${different.size} maps"
        )
      different.take(1)
    }
  }

  private def toLines(rows: List[StorelineRow]): Vector[ShopLine] = {
    // Something sold in several places can be listed once for each
    val matched =
      rows.distinctBy(_.copy(places = List.empty, shopVersions = List.empty)).flatMap { row =>
        val found = items.find(row.item)
        if (found.isEmpty)
          note("Things for sale that aren't one of our items, which were left out", s"${row.displayName} (${row.page})")
        found.map(row -> _)
      }

    matched
      .groupBy((_, found) => found.item)
      .toVector
      .map((_, sameItem) => toLine(sameItem.map(_._1), sameItem.head._2))
      .sortBy(line => line.item: Int)
  }

  private def toLine(rows: List[StorelineRow], found: ItemMatcher.Match): ShopLine = {
    val row = rows.head
    val stocks = rows.map(_.stock).distinct
    if (stocks.sizeIs > 1)
      note("Items listed twice with different stock, of which the first was used", s"${row.displayName} (${row.page})")

    ShopLine(
      found.item,
      pricing(rows, found.value),
      row.stock match {
        case Stock.Limited(quantity) => Some(quantity)
        case Stock.Unlimited => None
        case Stock.Unstated =>
          note("Things for sale without a stock number, which were taken as unlimited", s"${row.displayName} (${row.page})")
          None
      },
      row.restockTicks,
      modes = Set.empty,
      label = None
    )
  }

  private def pricing(rows: List[StorelineRow], value: Int): Pricing = {
    val offers = rows.map(row => Offer(bundleSize(row.displayName), price(row)))

    (rows, offers) match {
      case (List(row @ StorelineRow(page = page, stock = Stock.Limited(_))), List(offer)) if row.rise > 0 =>
        offer match {
          case Offer(1, List(Cost(currency, amount))) =>
            val rising = new Pricing.Rising(currency, value, row.markup, row.rise)
            if (ShopPricing.unitPrice(rising, alreadySold = 0) == amount)
              return rising
            else
              note(
                "Prices set by hand on the wiki in a table whose prices rise. They were taken as never changing.",
                s"${row.displayName} ($page): $amount, where the item's value gives ${ShopPricing.unitPrice(rising, alreadySold = 0)}"
              )
          case Offer(size, _) if size > 1 =>
            note("Bundles with a limited stock and a price that rises, which was taken as never changing", s"${row.displayName} ($page)")
          case _ => ()
        }
      case _ =>
        if (rows.sizeIs > 1 && rows.exists(row => row.rise > 0 && row.stock.isInstanceOf[Stock.Limited]))
          note("Items sold in several ways with a price that rises, which was taken as never changing", s"${rows.head.displayName} (${rows.head.page})")
    }

    rows.zip(offers).foreach { case (row, offer) =>
      if (offer.size > 1 && row.stock.isInstanceOf[Stock.Limited])
        note("Bundles with a limited stock, which was taken as a number of bundles", s"${row.displayName} (${row.page})")
    }
    Pricing.Fixed(NonEmptyList.fromListUnsafe(offers.distinct))
  }

  private def tradesAt(page: String): List[ShopTrade] =
    details.trades.getOrElse(page, List.empty)

  /** Whether a trade is how the shop sells something, rather than another way to get it. The shop's
    * table only has one part of a price that's in several items, which is how to tell. */
  private def isPrice(trade: ShopTrade, row: StorelineRow): Boolean =
    trade.quantity.contains(bundleSize(row.displayName)) &&
      trade.materials.exists((name, quantity) => name.equalsIgnoreCase(row.currency) && quantity == row.price) &&
      items.find(trade.item).map(_.item) == items.find(row.item).map(_.item)

  private def price(row: StorelineRow): List[Cost] =
    tradesAt(row.page).filter(_.materials.sizeIs > 1).find(isPrice(_, row)) match {
      case Some(trade) =>
        note(
          "Prices in several items. Check that none of them becomes what's bought, and if one does, leave it out in overrides.json.",
          s"${row.displayName} (${row.page}): ${trade.materials.map((name, quantity) => s"${quantity.getOrElse("?")} $name").mkString(", ")}"
        )
        trade.materials.flatMap((name, quantity) =>
          items.find(name).zip(quantity) match {
            case Some((found, quantity)) => Some(Cost(ShopCurrency.OfItem(found.item), quantity))
            case None =>
              note("Parts of a price that couldn't be read, which were left out of it", s"$name for ${row.displayName} (${row.page})")
              None
          }
        )

      case None => singlePrice(row)
    }

  private def singlePrice(row: StorelineRow): List[Cost] =
    row.price.filter(_ > 0 && !row.currency.equalsIgnoreCase(free)).toList.map(Cost(currency(row), _))

  private def currency(row: StorelineRow): ShopCurrency =
    items.find(row.currency) match {
      case Some(found) => ShopCurrency.OfItem(found.item)
      case None =>
        val name = currencies.getOrElse(row.currency.toLowerCase, row.currency)
        note("Currencies that aren't items, which were taken as points", name)
        ShopCurrency.Points(name)
    }
}
