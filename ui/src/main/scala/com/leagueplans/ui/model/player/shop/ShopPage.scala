package com.leagueplans.ui.model.player.shop

import com.leagueplans.common.model.Shop

/** A shop as players know it, with all of its stock tables
  *
  * @param id the ID of the shop's wiki page, which its stock tables share
  * @param tables never empty. Most shops have one.
  */
final case class ShopPage(id: Int, tables: List[Shop]) {
  val name: String = tables.head.name
  val kinds: List[String] = tables.flatMap(_.kinds).distinct
  val locations: List[Shop.Location] = tables.flatMap(_.locations).distinct
  val regions: List[String] = locations.flatMap(_.region).distinct

  /** Whether the stock depends on where the shop is, as with market stalls that share a page */
  val stockVariesByLocation: Boolean = tables.map(_.locations).distinct.sizeIs > 1

  /** The stock that the shop has without doing anything for it. A shop whose stock always depends on
    * something, such as the player's progress, has none. */
  val usual: Option[Shop] =
    if (tables.sizeIs == 1 || (stockVariesByLocation && tables.forall(_.label.nonEmpty))) tables.headOption
    else tables.find(_.label.isEmpty)

  /** Where the shop has the stock, with each location's index in [[locations]] */
  def locationsOf(stock: Option[Shop]): List[(Shop.Location, Int)] =
    locations.zipWithIndex.filter((location, _) => stock.forall(_.locations.contains(location)))
}
