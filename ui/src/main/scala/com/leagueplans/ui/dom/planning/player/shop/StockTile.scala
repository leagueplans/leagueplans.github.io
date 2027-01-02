package com.leagueplans.ui.dom.planning.player.shop

import com.leagueplans.common.model.ShopLine.Pricing
import com.leagueplans.common.model.{Item, Shop, ShopLine, ShopPricing, ShopRefresh}
import com.leagueplans.ui.model.player.Cache
import com.leagueplans.ui.model.player.shop.PurchaseDraft
import com.leagueplans.uicommon.facades.floatingui.Placement
import com.leagueplans.uicommon.utils.dom.ElementOps.scrollToNearest
import com.leagueplans.uicommon.utils.scala.IntOps.withCommas
import com.leagueplans.uicommon.wrappers.floatingui.FloatingConfig
import com.raquo.airstream.core.Signal
import com.raquo.airstream.eventbus.EventBus
import com.raquo.airstream.state.Var
import com.raquo.laminar.api.{L, StringSeqValueMapper, enrichSource, eventPropToProcessor, seqToModifier, textToTextNode}

import scala.scalajs.js
import scala.scalajs.js.annotation.JSImport

/** One of the things that a shop sells: its picture, with how many the shop has over it as in the
  * game, its name, and its price */
object StockTile {
  /** Clicking the tile opens the card for buying the item, or closes it again.
    *
    * @param table the stock table that the line is from
    */
  def apply(line: ShopLine, table: Shop, ctx: ShopContext): L.Button = {
    val item = ctx.item(line.item)
    val popover = ctx.buying.popover
    val bought = ctx.buying.bought(table.id, line.item)
    // Which of the step's purchases the card is adding to, if one's been picked
    val chosen = Var(Option.empty[Int])
    // The stock carries on from what the step has bought
    val shelf = Signal.combine(bought, chosen.signal).map((bought, chosen) =>
      PurchaseDraft.shelf(line, PurchaseCard.pick(bought, chosen).map(_.purchase), ctx.refresh)
    ).distinct

    L.button(
      L.cls(ShopStyles.tile),
      L.tpe("button"),
      L.aria.label <-- shelf.map(shelf => (s"Buy ${item.fullName}" :: facts(line, shelf, ctx).take(1)).mkString(", ")),
      L.aria.hasPopup(true),
      popover.closesWithAnchor,
      L.inContext { node =>
        val isOpen = popover.isAnchoredTo(node.ref)
        def open(amount: Option[Int], bought: List[ShopBuying.Bought]): Unit = {
          chosen.set(None)
          ctx.tooltip.close()
          popover.open(
            node.ref,
            PurchaseCard(line, table, amount, ctx.buying.bought(table.id, line.item), bought, chosen, ctx, () => popover.close()),
            ctx.buying.boundary()
          )
        }
        val openings = EventBus[Option[Int]]()
        List(
          L.cls(ShopStyles.selected) <-- isOpen,
          L.aria.expanded <-- isOpen,
          isOpen.changes.filter(!_) --> (_ => chosen.set(None)),
          L.onClick.compose(_.sample(isOpen, bought)) --> ((isOpen, bought) =>
            if (isOpen) popover.close() else open(None, bought)
          ),
          openings.events.withCurrentValueOf(bought) --> (open(_, _)),
          // Waits for the page to be in place, and scrolled to where it starts
          L.onMountCallback(_ => ctx.navigation.takeCard(line.item).foreach(amount =>
            js.timers.setTimeout(0) {
              node.ref.scrollToNearest()
              openings.emit(amount)
            }
          )),
          ctx.tooltip.register(
            tooltip(item, shelf.map(facts(line, _, ctx))),
            FloatingConfig.basicTooltip(Placement.bottom, offset = 6),
            suppressed = isOpen
          )
        )
      },
      L.div(
        L.cls(Styles.stockPicture),
        ItemPicture.full(item),
        L.child <-- shelf.map(_.stock match {
          // No commas, as in the game
          case Some(stock) => L.span(L.cls(Styles.stock), stock.toString)
          case None => L.span(L.cls(Styles.stock, Styles.unlimited), "∞")
        })
      ),
      L.div(
        L.cls(ShopStyles.tileText),
        L.span(L.cls(ShopStyles.tileName), item.fullName),
        L.span(L.cls(ShopStyles.detail), bundle(line), L.child <-- shelf.map(shelf => PriceElement(nextTotal(line, shelf.sold), ctx.cache)))
      )
    )
  }

  private def facts(line: ShopLine, shelf: PurchaseDraft.Shelf, ctx: ShopContext): List[String] =
    List(
      Some(s"${bundle(line)}${ShopText.total(nextTotal(line, shelf.sold), ctx.cache)}"),
      line.label,
      Some(stockLeft(line, shelf)),
      // Otherwise, buying some or reopening the shop restocks everything
      line.restockTicks
        .filter(_ => line.stock.nonEmpty && ctx.refresh == ShopRefresh.World)
        .map(ticks => s"Restocks one every ${ShopText.restockTime(ticks)}")
    ).flatten

  private def stockLeft(line: ShopLine, shelf: PurchaseDraft.Shelf): String =
    (shelf.stock, line.stock) match {
      case (Some(left), Some(full)) if left < full => s"${left.withCommas} in stock, of ${full.withCommas}"
      case _ => ShopText.stock(line)
    }

  /** What the first purchase from a full shop costs, which can give several of the item */
  def firstTotal(line: ShopLine): ShopPricing.Total =
    nextTotal(line, sold = 0)

  /** What the next purchase costs, once some have been sold */
  private def nextTotal(line: ShopLine, sold: Int): ShopPricing.Total =
    line.pricing match {
      case rising: Pricing.Rising => Map(rising.currency -> ShopPricing.unitPrice(rising, sold))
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
