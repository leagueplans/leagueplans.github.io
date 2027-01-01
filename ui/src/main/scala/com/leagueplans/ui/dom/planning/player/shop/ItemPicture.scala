package com.leagueplans.ui.dom.planning.player.shop

import com.leagueplans.common.model.Item
import com.leagueplans.ui.dom.planning.player.item.StackIcon
import com.raquo.laminar.api.L

import scala.scalajs.js
import scala.scalajs.js.annotation.JSImport

/** An item's picture, to go beside its name or an amount of it */
object ItemPicture {
  /** As tall as a line of text */
  def inline(item: Item, quantity: Long = 1): L.Image =
    StackIcon.image(item, quantity.min(Int.MaxValue).toInt).amend(L.cls(Styles.inlinePicture))

  def small(item: Item): L.Image =
    StackIcon.image(item, quantity = 1).amend(L.cls(Styles.smallPicture))

  /** The size it is in the inventory */
  def full(item: Item): L.Image =
    StackIcon.image(item, quantity = 1).amend(L.cls(Styles.fullPicture))

  @js.native @JSImport("/styles/planning/player/shop/itemPicture.module.css", JSImport.Default)
  private object Styles extends js.Object {
    val inlinePicture: String = js.native
    val smallPicture: String = js.native
    val fullPicture: String = js.native
  }
}
