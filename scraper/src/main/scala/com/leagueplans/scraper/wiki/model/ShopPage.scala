package com.leagueplans.scraper.wiki.model

object ShopPage {
  /** @param shopVersion what stock tables call the version of the infobox that the map is for, if the page
    *                    says. See [[StorelineRow.shopVersions]]. */
  final case class Pin(map: MapPin, shopVersion: Option[String])
}

/** What a shop's own page says that isn't in `Bucket:Storeline`
  *
  * @param icon the icon that the game's map shows for the shop, such as "General store"
  * @param pins where the shop is on the map, in the order of its locations. A map that several versions of
  *             the infobox share is here once for each.
  */
final case class ShopPage(icon: Option[String], pins: Vector[ShopPage.Pin])
