package com.leagueplans.ui.dom.planning.player.shop

import com.leagueplans.common.model.ShopLine.Pricing
import com.leagueplans.common.model.{Item, ShopLine, ShopPricing, ShopRefresh}
import com.leagueplans.ui.model.player.Cache
import com.leagueplans.uicommon.facades.floatingui.Placement
import com.leagueplans.uicommon.utils.scala.IntOps.withCommas
import com.leagueplans.uicommon.wrappers.floatingui.FloatingConfig
import com.raquo.airstream.core.Signal
import com.raquo.laminar.api.{L, StringSeqValueMapper, textToTextNode}

import scala.scalajs.js
import scala.scalajs.js.annotation.JSImport

/** One of the things that a shop sells: its picture, with how many the shop has over it as in the
  * game, its name, and its price */
object StockTile {
  def apply(line: ShopLine, ctx: ShopContext): L.Div = {
    val item = ctx.item(line.item)
    L.div(
      L.cls(ShopStyles.tile),
      L.div(
        L.cls(Styles.stockPicture),
        ItemPicture.full(item),
        line.stock match {
          // No commas, as in the game
          case Some(stock) => L.span(L.cls(Styles.stock), stock.toString)
          case None => L.span(L.cls(Styles.stock, Styles.unlimited), "∞")
        }
      ),
      L.div(
        L.cls(ShopStyles.tileText),
        L.span(L.cls(ShopStyles.tileName), item.fullName),
        L.span(L.cls(ShopStyles.detail), bundle(line), PriceElement(firstTotal(line), ctx.cache))
      ),
      ctx.tooltip.register(
        tooltip(item, Signal.fromValue(facts(line, ctx))),
        FloatingConfig.basicTooltip(Placement.bottom, offset = 6)
      )
    )
  }

  private def facts(line: ShopLine, ctx: ShopContext): List[String] =
    List(
      Some(firstPrice(line, ctx.cache)),
      line.label,
      Some(ShopText.stock(line)),
      // Otherwise, buying some or reopening the shop restocks everything
      line.restockTicks
        .filter(_ => line.stock.nonEmpty && ctx.refresh == ShopRefresh.World)
        .map(ticks => s"Restocks one every ${ShopText.restockTime(ticks)}")
    ).flatten

  /** What the first purchase from a full shop costs, which can give several of the item */
  def firstTotal(line: ShopLine): ShopPricing.Total =
    line.pricing match {
      case rising: Pricing.Rising => Map(rising.currency -> ShopPricing.unitPrice(rising, alreadySold = 0))
      case Pricing.Fixed(offers) =>
        offers.toList.minBy(_.size).price.groupMapReduce(_.currency)(_.amount.toLong)(_ + _)
    }

  /** In words, such as "35 gp" or "100 for 35 gp" */
  def firstPrice(line: ShopLine, cache: Cache): String =
    s"${bundle(line)}${ShopText.total(firstTotal(line), cache)}"

  private def bundle(line: ShopLine): String =
    ShopPricing.smallestBundle(line.pricing) match {
      case 1 => ""
      case size => s"${size.withCommas} for "
    }

  def tooltip(item: Item, facts: Signal[List[String]]): L.Div =
    L.div(
      L.cls(Styles.tooltip),
      L.div(L.cls(Styles.tooltipName), item.fullName),
      L.children <-- facts.map(_.map(fact => L.div(fact)))
    )

  @js.native @JSImport("/styles/planning/player/shop/stockTile.module.css", JSImport.Default)
  private object Styles extends js.Object {
    val stockPicture: String = js.native
    val stock: String = js.native
    val unlimited: String = js.native
    val tooltip: String = js.native
    val tooltipName: String = js.native
  }
}
