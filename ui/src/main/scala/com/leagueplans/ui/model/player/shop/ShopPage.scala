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

  /** The stock that the shop has without doing anything for it. A shop whose stock always depends on
    * something, such as the player's progress, has none. */
  val usual: Option[Shop] =
    if (tables.sizeIs == 1) tables.headOption else tables.find(_.label.isEmpty)
}
