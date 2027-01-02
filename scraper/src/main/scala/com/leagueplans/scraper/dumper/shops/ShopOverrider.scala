package com.leagueplans.scraper.dumper.shops

import com.leagueplans.common.model.ShopScrape.Finding
import com.leagueplans.common.model.{Shop, ShopOverrides}
import com.leagueplans.scraper.wiki.model.StorelineRow

import scala.collection.mutable

private[shops] object ShopOverrider {
  private def name(region: Option[String]): String =
    region.getOrElse("no region")

  private def name(kinds: List[String]): String =
    if (kinds.isEmpty) "no kind" else kinds.mkString(" and ")

  private def name(page: String, table: Option[String]): String =
    page + table.fold("")(label => s" ($label)")
}

/** Replaces what was scraped with what the overrides say, and keeps track of what each one changed */
private[shops] final class ShopOverrider(overrides: ShopOverrides) {
  import ShopOverrider.name

  /** What each override that was used replaced, by what it's for and what it says */
  private val replaced = mutable.Map.empty[(String, String), mutable.LinkedHashSet[String]]

  private val regions = overrides.regions.map(entry => entry.place -> entry.region).toMap
  private val pages = overrides.shops.groupBy(_.page)

  private def use(what: String, now: String, scraped: String): Unit =
    replaced.getOrElseUpdate((what, now), mutable.LinkedHashSet.empty).add(scraped): Unit

  def rows(scraped: List[StorelineRow]): List[StorelineRow] =
    scraped.flatMap { row =>
      pages.getOrElse(row.page, List.empty).flatMap(_.items.get(row.item)).headOption match {
        case None => List(row)
        case Some(items) =>
          use(itemKey(row.page, row.item), itemsName(items), row.item)
          items.map(item => row.copy(item = item, displayName = item))
      }
    }

  def kinds(page: String, table: Option[String], scraped: List[String]): List[String] = {
    val onPage = pages.getOrElse(page, List.empty).filter(_.kinds.nonEmpty)
    onPage.find(entry => entry.table.nonEmpty && entry.table == table).orElse(onPage.find(_.table.isEmpty)) match {
      case Some(ShopOverrides.OnPage(page, entryTable, Some(kinds), _, _)) =>
        use(name(page, entryTable), name(kinds), name(scraped))
        kinds
      case _ => scraped
    }
  }

  /** @param scraped with the region that the wiki gives it */
  def location(scraped: Shop.Location): Shop.Location =
    regions.get(scraped.name) match {
      case Some(region) =>
        use(scraped.name, region, name(scraped.region))
        scraped.copy(region = Some(region))
      case None => scraped
    }

  /** Overrides that change nothing, and what the others replaced. A later scrape that replaces something
    * else has a different entry, which shows that the wiki changed. */
  def findings: (Option[Finding], Option[Finding]) = {
    val (needed, unneeded) =
      all.map { case key @ (what, now) => (what, now, replaced.get(key).toList.flatten.filterNot(_ == now).sorted) }
        .partition((_, _, before) => before.nonEmpty)

    (
      finding(ShopOverrides.unneeded, unneeded.map((what, now, _) => s"$what: $now")),
      finding(
        "Overrides, with what they replaced. One is only new here if it was added, or if the wiki has changed what's under it.",
        needed.map((what, now, before) => s"$what: $now instead of ${before.mkString(" or ")}")
      )
    )
  }

  private def finding(title: String, entries: List[String]): Option[Finding] =
    Option.when(entries.nonEmpty)(Finding(title, entries.sorted))

  /** What each override is for, and what it says */
  private def all: List[(String, String)] =
    overrides.regions.map(entry => entry.place -> entry.region) ++
      overrides.shops.flatMap(shop =>
        shop.kinds.map(kinds => name(shop.page, shop.table) -> name(kinds)).toList ++
          shop.items.toList.map((item, items) => itemKey(shop.page, item) -> itemsName(items))
      )

  private def itemKey(page: String, item: String): String =
    s"$item ($page)"

  private def itemsName(items: List[String]): String =
    if (items.isEmpty) "nothing" else items.mkString(", ")
}
