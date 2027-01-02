package com.leagueplans.scraper.wiki.model

object ShopPage {
  /** @param shopVersion what stock tables call the version of the infobox that the map is for, if the page
    *                    says. See [[StorelineRow.shopVersions]].
    * @param place what the page calls the place, if the map is from a table of locations */
  final case class Pin(map: MapPin, shopVersion: Option[String], place: Option[String])
}

/** What a shop's own page says that isn't in `Bucket:Storeline`
  *
  * @param icon the icon that the game's map shows for the shop, such as "General store"
  * @param pins where the shop is on the map, in the order of its locations. A map that several versions of
  *             the infobox share is here once for each. They're from the page's tables of locations if the
  *             infobox has no map.
  */
final case class ShopPage(icon: Option[String], pins: Vector[ShopPage.Pin])
