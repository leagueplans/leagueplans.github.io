package com.leagueplans.ui.dom.planning.player.shop

import com.leagueplans.common.model.{Item, ShopRefresh}
import com.leagueplans.ui.model.player.Cache
import com.leagueplans.ui.model.player.shop.{Purchases, ShopCatalogue, ShopSearch}
import com.leagueplans.uicommon.dom.Tooltip

/** What the section's pages are drawn from. It's replaced when the plan's game mode changes. */
final class ShopContext(
  val purchases: Purchases,
  val cache: Cache,
  val navigation: ShopNavigation,
  val buying: ShopBuying,
  val tooltip: Tooltip
) {
  val catalogue: ShopCatalogue = ShopCatalogue(purchases)
  val refresh: ShopRefresh = purchases.refresh
  val search: ShopSearch = ShopSearch(catalogue, cache.items)

  def item(id: Item.ID): Item = cache.items(id)
}
