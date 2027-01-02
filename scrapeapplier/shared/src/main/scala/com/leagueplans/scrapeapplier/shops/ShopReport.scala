package com.leagueplans.scrapeapplier.shops

import com.leagueplans.common.model.ShopLine.{Offer, Pricing}
import com.leagueplans.common.model.ShopScrape.Finding
import com.leagueplans.common.model.{Item, Shop, ShopCurrency, ShopLine, ShopOverrides, ShopPricing}
import com.leagueplans.scrapeapplier.ReportMarkdown.{code, section, wikiLink}
import com.leagueplans.scrapeapplier.shops.ShopUpdate.{DetailsChange, Gone, LineChange}

/** Describes what applying a scrape of the shops did in Markdown, for whoever decides whether to
  * accept it
  *
  * @param newFindings what the scrape said that a person should look at, and the last one didn't
  */
final class ShopReport(update: ShopUpdate, newFindings: List[Finding], problems: List[String], itemName: Item.ID => String) {
  /** Everything that changed, starting with what most needs looking at */
  def full: String = {
    val (stopped, others) = update.changes.partition(_.after.isEmpty)
    val (started, changed) = others.partition(_.before.isEmpty)
    val (switched, ordinary) = changed.partition(_.isDifferentKindOfPrice)
    // What an override kept right may have gone back to being wrong
    val (overrides, otherFindings) = newFindings.partition(_.title == ShopOverrides.unneeded)

    join(
      List(Some(summary), section("Problems", "Nothing was applied, as it would have broken saved plans.", problems.map(code))) ++
        needsPerson ++
        overrides.map(describe) ++
        List(
          section(
            "No longer sold",
            "These were accepted. Check that they aren't mistakes on the wiki.",
            describe(stopped)
          ),
          section(
            "Prices that switched between rising with each sale and never changing",
            "These were accepted. One that never changes is usually typed in by hand on the wiki, so check that it's right.",
            describe(switched)
          )
        ) ++
        otherFindings.map(describe) ++
        List(
          section("New shops", "", update.added.toList.map(shop => s"${shop.id}: ${link(shop)}, selling ${shop.lines.size}")),
          section("Newly sold", "", describe(started)),
          section("Changed", "", describe(ordinary)),
          section("Other changes to shops", "", update.details.toList.map(describe))
        )
    )
  }

  /** Only what's left for a person, if anything is */
  def leftovers: Option[String] =
    Option.when(needsPerson.flatten.nonEmpty)(join(needsPerson))

  private val needsPerson: List[Option[String]] =
    List(
      section(
        "Shops that have gone, and were kept",
        "Each may have been renamed, so it was left as it was. To settle one, move its ID from `shops` to `retired` in `shops/shops.json`, with the ID of the shop that replaced it, or `null` if none did.",
        update.gone.toList.map(describe)
      ),
      section(
        "Sold in different amounts, and held back",
        "The amounts come from how the wiki words an item's name, so these may be mistakes. The old price was kept. To accept one, change it in `shops/shops.json`.",
        describe(update.held)
      )
    )

  private def summary: String =
    // Not a multi-line string, which would have whatever line endings Git checked this file out with
    List(
      "## Shop changes",
      "| New shops | Newly sold | No longer sold | Changed | Left for a person |",
      "|---|---|---|---|---|",
      s"| ${update.added.size} | ${update.changes.count(_.before.isEmpty)} | ${update.changes.count(_.after.isEmpty)} " +
        s"| ${update.changes.count(change => change.before.nonEmpty && change.after.nonEmpty)} | ${update.gone.size + update.held.size} |"
    ).mkString("\n")

  private def join(sections: List[Option[String]]): String =
    sections.flatten.mkString("", "\n\n", "\n")

  private def describe(finding: Finding): Option[String] =
    section(finding.title, "These weren't in the last scrape.", finding.entries.map(code))

  private def describe(gone: Gone): String = {
    val candidates =
      if (gone.candidates.isEmpty) ""
      else s", which may now be ${gone.candidates.map(shop => s"${shop.id}: ${link(shop)}").mkString(" or ")}"
    s"${gone.shop.id}: ${link(gone.shop)}$candidates"
  }

  private def describe(changes: Vector[LineChange]): List[String] =
    changes.toList.map { change =>
      val terms = (change.before, change.after) match {
        case (Some(before), Some(after)) =>
          List(
            field("price", before, after)(price),
            field("stock", before, after)(_.stock.fold("unlimited")(_.toString)),
            field("restock ticks", before, after)(_.restockTicks.fold("unknown")(_.toString)),
            field("label", before, after)(_.label.getOrElse("none"))
          ).flatten.mkString("; ")
        case (before, after) => before.orElse(after).fold("")(line => code(price(line)))
      }
      val line = change.before.orElse(change.after)
      val modes = line.toList.flatMap(_.modes.map(_.wikiLabel)).sorted
      val only = if (modes.isEmpty) "" else s" (${modes.mkString(", ")})"
      s"${link(change.shop)}, ${line.fold("")(line => code(itemName(line.item)))}$only: $terms"
    }

  private def describe(change: DetailsChange): String = {
    val fields =
      List(
        field("name", change.before, change.after)(_.name),
        field("label", change.before, change.after)(_.label.getOrElse("none")),
        field("kinds", change.before, change.after)(_.kinds.mkString(", ")),
        field("places", change.before, change.after)(_.locations.map(describe).mkString("; ")),
        field("trades left out", change.before, change.after)(_.omittedTrades.toString)
      ).flatten
    s"${link(change.after)}: ${fields.mkString("; ")}"
  }

  private def describe(location: Shop.Location): String = {
    val point = location.point.fold("not on the map")(point => s"${point.x}, ${point.y}, ${point.plane}")
    s"${location.name} (${location.region.getOrElse("no region")}, $point)"
  }

  private def field[T](name: String, before: T, after: T)(value: T => String): Option[String] =
    Option.when(value(before) != value(after))(s"$name ${code(value(before))} → ${code(value(after))}")

  private def price(line: ShopLine): String =
    line.pricing match {
      case Pricing.Fixed(offers) => offers.toList.map(price).mkString(", or ")
      case rising @ Pricing.Rising(currency, value, markup, rise) =>
        s"${ShopPricing.unitPrice(rising, alreadySold = 0)} ${name(currency)}, rising (${percent(markup)} of $value, then ${percent(rise)} each)"
    }

  private def price(offer: Offer): String = {
    val costs =
      if (offer.price.isEmpty) "free"
      else offer.price.map(cost => s"${cost.amount} ${name(cost.currency)}").mkString(" + ")
    if (offer.size == 1) costs else s"$costs for ${offer.size}"
  }

  private def percent(tenths: Int): String =
    s"${BigDecimal(tenths) / 10}%"

  private def name(currency: ShopCurrency): String =
    currency match {
      case ShopCurrency.OfItem(item) => itemName(item)
      case ShopCurrency.Points(name) => name
    }

  private def link(shop: Shop): String =
    wikiLink(shop.name + shop.label.fold("")(label => s" ($label)"), shop.name)
}
