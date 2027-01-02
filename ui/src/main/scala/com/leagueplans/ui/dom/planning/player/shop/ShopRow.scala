package com.leagueplans.ui.dom.planning.player.shop

import com.leagueplans.common.model.{Item, Shop}
import com.leagueplans.ui.dom.planning.player.shop.ShopNavigation.View
import com.leagueplans.ui.model.player.shop.{ShopPage, ShopSearch}
import com.leagueplans.uicommon.facades.floatingui.Placement
import com.leagueplans.uicommon.utils.laminar.LaminarOps.withResizeObserver
import com.leagueplans.uicommon.utils.scala.IntOps.withCommas
import com.leagueplans.uicommon.wrappers.floatingui.FloatingConfig
import com.raquo.airstream.core.Signal
import com.raquo.airstream.state.Var
import com.raquo.laminar.api.{L, eventPropToProcessor, seqToModifier, textToTextNode}
import org.scalajs.dom.{ResizeObserverBoxOption, ResizeObserverOptions}

import scala.scalajs.js
import scala.scalajs.js.annotation.JSImport

/** Lists of shops, each a row with its name, its location, and pictures of as many of its items as
  * fit. Clicking a row opens the shop. */
object ShopRow {
  private val pageSize = 30
  /** The most pictures in a row, however wide it is */
  private val mostPictures = 24
  // These match the stylesheet
  private val pictureWidth = 30
  private val moreWidth = 66
  private val rowPadding = 14

  /** @param first items to show before the shop's others, such as those that a search matched
    * @param note something to say before the shop's location, such as the kind that was searched for
    */
  def list(
    shops: List[ShopPage],
    ctx: ShopContext,
    showAll: Var[Boolean],
    query: String = "",
    first: Item.ID => Boolean = _ => false,
    note: ShopPage => Option[String] = _ => None
  ): L.Div = {
    val width = Var(0.0)
    L.div(
      L.cls(ShopStyles.rows),
      L.withResizeObserver(new ResizeObserverOptions { box = ResizeObserverBoxOption.`content-box` })(entry =>
        width.set(entry.contentRect.width)
      ),
      L.children <-- shownOf(shops, pageSize, showAll)(row(_, ctx, width.signal, query, first, note)),
      showAllButton(shops.size, pageSize, "shops", showAll)
    )
  }

  /** The start of a long list, and then the rest once it's asked for. The start keeps its elements, as
    * the browser would otherwise scroll to stay with the button, at the end of the list. */
  def shownOf[A](all: List[A], shown: Int, showAll: Var[Boolean])(draw: A => L.HtmlElement): Signal[List[L.HtmlElement]] = {
    val (start, rest) = all.splitAt(shown)
    val startElements = start.map(draw)
    showAll.signal.map(if (_) startElements ++ rest.map(draw) else startElements)
  }

  /** Shows the rest of a long list */
  def showAllButton(size: Int, shown: Int, what: String, showAll: Var[Boolean]): L.Modifier[L.HtmlElement] =
    L.when(size > shown)(
      L.child.maybe <-- showAll.signal.map(all =>
        Option.unless(all)(
          L.button(
            L.cls(Styles.showAll),
            L.tpe("button"),
            s"Show all ${size.withCommas} $what",
            L.onClick.mapTo(true) --> showAll.writer
          )
        )
      )
    )

  /** How many pictures fit in a row with room to say how many are left out */
  private[shop] def fitting(items: Int, width: Double): Int = {
    val available = width - rowPadding
    if (items <= mostPictures && items * pictureWidth <= available) items
    else ((available - moreWidth) / pictureWidth).toInt.max(1).min(mostPictures).min(items)
  }

  private def row(
    page: ShopPage,
    ctx: ShopContext,
    width: Signal[Double],
    query: String,
    first: Item.ID => Boolean,
    note: ShopPage => Option[String]
  ): L.Div = {
    // Sorting keeps the shop's order for the rest
    val items = ctx.catalogue.itemsOf(page).sortBy(!first(_)).map(ctx.item)
    L.div(
      L.cls(ShopStyles.row),
      // Its clickable area is the whole row, under the pictures
      L.button(
        L.cls(ShopStyles.rowName),
        L.tpe("button"),
        page.name,
        L.onClick --> (_ => ctx.navigation.open(View.OfShop(page.id)))
      ),
      L.div(
        L.cls(ShopStyles.detail),
        note(page).map(note => s"$note · ").getOrElse(""),
        locations(page, ctx, query)
      ),
      L.div(
        L.cls(Styles.pictures),
        L.children <-- width.map(fitting(items.size, _)).distinct.map { shown =>
          items.take(shown).map(picture(_, page, ctx)).toList ++
            Option.when(shown < items.size)(L.span(L.cls(Styles.more), s"+${(items.size - shown).withCommas} more"))
        }
      )
    )
  }

  /** Opens the shop at the item */
  private def picture(item: Item, page: ShopPage, ctx: ShopContext): L.Button =
    L.button(
      L.cls(Styles.pictureButton),
      L.tpe("button"),
      L.aria.label(s"${item.fullName}, at ${page.name}"),
      ItemPicture.small(item),
      L.onClick --> { _ =>
        ctx.navigation.chooseStockWith(page, ctx.catalogue.stock(_).exists(_.item == item.id))
        ctx.navigation.openAt(page.id, item.id, amount = None)
      },
      ctx.tooltip.register(
        StockTile.tooltip(item, ctx.navigation.stockOf(page).map(stockFacts(_, item, page, ctx))),
        FloatingConfig.basicTooltip(Placement.bottom, offset = 6)
      )
    )

  /** What the item costs and how many there are. A shop whose stock hasn't been chosen has no price
    * to give. */
  private def stockFacts(
    chosen: Option[Shop],
    item: Item,
    page: ShopPage,
    ctx: ShopContext
  ): List[String] = {
    val tables = chosen match {
      case Some(table) => table :: page.tables.filter(_ != table)
      case None => List.empty
    }
    tables.flatMap(ctx.catalogue.stock).find(_.item == item.id).toList.map(line =>
      s"${StockTile.firstPrice(line, ctx.cache)} · ${ShopText.stock(line).toLowerCase}"
    )
  }

  def locations(page: ShopPage, ctx: ShopContext, query: String = ""): L.Span = {
    val locations = ShopText.locations(page, query)
    L.span(
      locations.text,
      locations.all.map(all =>
        List[L.Modifier[L.HtmlElement]](
          L.cls(Styles.hoverable),
          ctx.tooltip.register(
            L.div(all.map(location => L.div(location))),
            FloatingConfig.basicTooltip(Placement.bottom, offset = 6)
          )
        )
      ).getOrElse(List.empty)
    )
  }

  /** The kind of shop that a search matched */
  def matchedKind(query: String)(page: ShopPage): Option[String] =
    page.kinds.find(ShopSearch.matching(_, query).nonEmpty)

  @js.native @JSImport("/styles/planning/player/shop/shopRow.module.css", JSImport.Default)
  private object Styles extends js.Object {
    val showAll: String = js.native
    val pictures: String = js.native
    val more: String = js.native
    val pictureButton: String = js.native
    val hoverable: String = js.native
  }
}
