package com.leagueplans.ui.dom.planning.player.shop

import com.leagueplans.common.model.{Item, ShopRefresh}
import com.leagueplans.ui.dom.planning.map.PinnedMap.Landmark
import com.leagueplans.ui.model.player.Cache
import com.leagueplans.ui.model.player.shop.{Purchases, ShopCatalogue, ShopSearch}
import com.leagueplans.uicommon.dom.{ContextMenu, Tooltip}
import com.raquo.airstream.core.Signal

/** What the section's pages are drawn from. It's replaced when the plan's game mode changes.
  *
  * @param steps where the plan's steps are, for the maps of shops
  */
final class ShopContext(
  val purchases: Purchases,
  val cache: Cache,
  val navigation: ShopNavigation,
  val buying: ShopBuying,
  val tooltip: Tooltip,
  val contextMenu: ContextMenu,
  val steps: Signal[List[Landmark]]
) {
  val catalogue: ShopCatalogue = ShopCatalogue(purchases)
  val refresh: ShopRefresh = purchases.refresh
  val search: ShopSearch = ShopSearch(catalogue, cache.items)

  def item(id: Item.ID): Item = cache.items(id)
}
