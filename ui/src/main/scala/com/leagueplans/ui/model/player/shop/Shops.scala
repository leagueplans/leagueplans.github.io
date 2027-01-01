package com.leagueplans.ui.model.player.shop

import com.leagueplans.common.model.Shop
import com.leagueplans.ui.model.player.LazyData
import io.circe.Decoder
import io.circe.scalajs.decodeJs

import scala.scalajs.js

object Shops {
  val none: Shops = Shops(List.empty)

  def apply(shops: Iterable[Shop], replacements: Map[Shop.ID, Shop.ID] = Map.empty): Shops =
    new Shops(shops.map(shop => shop.id -> shop).toMap, replacements)

  /** @param json shops.json as it was parsed: the shops, and those that have gone, each with the ID of
    *             the one that replaced it or null */
  def fromJson(json: js.Any): Either[Throwable, Shops] = {
    val file = json.asInstanceOf[js.Dynamic]
    decodeJs[List[(Shop.ID, Option[Shop.ID])]](file.retired.asInstanceOf[js.Any]).map(retired =>
      new Shops(
        new LazyShops(LazyData.keyed(file.shops.asInstanceOf[js.Array[js.Dynamic]])(Shop.ID(_))),
        retired.collect { case (id, Some(replacement)) => id -> replacement }.toMap
      )
    )
  }

  private final class LazyShops(json: Map[Shop.ID, js.Dynamic]) extends LazyData[Shop.ID, Shop](json)
}

/** The game's shops, decoded as they're first looked up, as most plans only use a few */
final class Shops private (byID: Map[Shop.ID, Shop], replacements: Map[Shop.ID, Shop.ID]) {
  /** The shop that an ID stands for now, which is another if that shop was replaced */
  def get(id: Shop.ID): Option[Shop] =
    byID.get(replacements.getOrElse(id, id))

  def all: Iterable[Shop] =
    byID.values
}
