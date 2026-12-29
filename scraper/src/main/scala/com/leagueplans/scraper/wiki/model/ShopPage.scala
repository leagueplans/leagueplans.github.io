package com.leagueplans.scraper.wiki.model

/** What a shop's own page says that isn't in `Bucket:Storeline`
  *
  * @param icon the icon that the game's map shows for the shop, such as "General store"
  * @param pins where the shop is on the map, in the order of its locations
  */
final case class ShopPage(icon: Option[String], pins: Vector[MapPin])
