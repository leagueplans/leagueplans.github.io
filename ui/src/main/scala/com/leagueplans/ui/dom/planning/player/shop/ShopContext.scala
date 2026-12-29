package com.leagueplans.ui.dom.planning.player.shop

import com.leagueplans.common.model.{Item, ShopRefresh}
import com.leagueplans.ui.model.player.Cache
import com.leagueplans.ui.model.player.shop.{ShopCatalogue, ShopSearch}
import com.leagueplans.uicommon.dom.Tooltip

/** What the section's pages are drawn from. It's replaced when the plan's game mode changes. */
final class ShopContext(
  val catalogue: ShopCatalogue,
  val refresh: ShopRefresh,
  val cache: Cache,
  val navigation: ShopNavigation,
  val tooltip: Tooltip
) {
  val search: ShopSearch = ShopSearch(catalogue, cache.items)

  def item(id: Item.ID): Item = cache.items(id)
}
