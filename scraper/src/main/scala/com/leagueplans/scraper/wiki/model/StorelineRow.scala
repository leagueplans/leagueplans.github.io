package com.leagueplans.scraper.wiki.model

object StorelineRow {
  enum Stock {
    case Unlimited
    case Limited(quantity: Int)
    /** The wiki gives no number. That's how it lists some things that are only bought from
      * players, and a few that are for sale without a limit. */
    case Unstated
  }
}

/** A row of `Bucket:Storeline`, which is one item in one of a shop's stock tables.
  *
  * @param page the title of the shop's page
  * @param item the title of the item's page, or of a redirect to it
  * @param displayName the item's name as the shop's table shows it
  * @param label what tells the table apart from others on the page, if anything does
  * @param price what the shop sells the item for, or None if it doesn't
  * @param markup the price in tenths of a percent of the item's value
  * @param rise how much each sale adds to the price, in tenths of a percent of the item's value
  * @param places where the shop is, as wikitext, with the regions that each is in
  * @param shopVersions which versions of the page's infobox sell the item, such as a shopkeeper after a
  *                     quest. It's empty if the page doesn't say, as most don't.
  */
final case class StorelineRow(
  page: String,
  item: String,
  displayName: String,
  label: Option[String],
  price: Option[Int],
  currency: String,
  markup: Int,
  rise: Int,
  stock: StorelineRow.Stock,
  restockTicks: Option[Int],
  places: List[(String, String)],
  shopVersions: List[String]
)
