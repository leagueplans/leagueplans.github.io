package com.leagueplans.ui.model.player.shop

import com.leagueplans.common.model.{Item, Shop, ShopLine}

object ShopCatalogue {
  /** A shop's terms for an item
    *
    * @param tables the shop's stock tables that sell the item on these terms, which is never empty
    */
  final case class Seller(page: ShopPage, tables: List[Shop], line: ShopLine)
}

/** Every shop, and what each sells in a plan's game mode. Building it decodes all of them. */
final class ShopCatalogue(purchases: Purchases) {
  import ShopCatalogue.Seller

  /** By name */
  val pages: Vector[ShopPage] =
    purchases.shops.all.toVector
      .groupBy(_.pageID)
      .map((id, tables) => ShopPage(id, tables.sortBy(_.id: Int).toList))
      .toVector
      .sortBy(page => (page.name.toLowerCase, page.id))

  private val stocks: Map[Shop.ID, Vector[ShopLine]] =
    pages.flatMap(_.tables).map(table => table.id -> purchases.stock(table)).toMap

  private val pageOf: Map[Shop.ID, ShopPage] =
    pages.flatMap(page => page.tables.map(_.id -> page)).toMap

  private val sellersOf: Map[Item.ID, Vector[Seller]] =
    pages
      .flatMap(page => page.tables.flatMap(table => stock(table).map(line => (page, table, line))))
      .groupBy((_, _, line) => line.item)
      .view
      .mapValues(offers =>
        // Tables that sell the item on the same terms are one choice
        offers.groupBy((page, _, line) => (page.id, line.pricing, line.stock)).values.map(same =>
          Seller(same.head._1, same.map(_._2).toList, same.head._3)
        ).toVector.sortBy(seller => (seller.page.name.toLowerCase, seller.tables.head.id: Int))
      )
      .toMap

  /** What a stock table sells in the plan's game mode */
  def stock(table: Shop): Vector[ShopLine] =
    stocks.getOrElse(table.id, Vector.empty)

  /** The items a shop sells, from any of its stock tables */
  def itemsOf(page: ShopPage): Vector[Item.ID] =
    page.tables.toVector.flatMap(stock).map(_.item).distinct

  /** Where an item can be bought, by the shop's name */
  def sellers(item: Item.ID): Vector[Seller] =
    sellersOf.getOrElse(item, Vector.empty)

  def shopsSelling(item: Item.ID): Int =
    sellers(item).map(_.page.id).distinct.size

  /** Every item that a shop sells */
  val items: Set[Item.ID] =
    sellersOf.keySet

  def page(shop: Shop.ID): Option[ShopPage] =
    pageOf.get(shop)
}
