package com.leagueplans.ui.dom.planning.player.shop

import com.leagueplans.common.model.Item
import com.leagueplans.ui.dom.planning.map.PinnedMap
import com.leagueplans.ui.dom.planning.player.card.Card
import com.leagueplans.ui.dom.planning.player.shop.ShopNavigation.{View, Visit}
import com.leagueplans.ui.model.plan.WorldPoint
import com.leagueplans.ui.model.player.shop.ShopPage
import com.leagueplans.uicommon.dom.{Button, ContextMenuList}
import com.leagueplans.uicommon.utils.laminar.EventProcessorOps.handled
import com.leagueplans.uicommon.utils.scala.IntOps.withCommas
import com.raquo.airstream.core.Signal
import com.raquo.laminar.api.{L, StringSeqValueMapper, eventPropToProcessor, nodeOptionToModifier, nodeSeqToModifier, textToTextNode}
import org.scalajs.dom

import scala.scalajs.js
import scala.scalajs.js.annotation.JSImport

/** A list of shops as a map, in place of the list */
object ShopMap {
  /** A shop to put on the map
    *
    * @param note something more to say about it, such as what an item costs there
    * @param first items to name before the shop's others, such as those that a search matched
    * @param open opens the shop
    */
  final case class Entry(page: ShopPage, note: Option[String], first: Item.ID => Boolean, open: () => Unit)

  /** A shop at one of its locations */
  private final case class Spot(entry: Entry, location: Int) {
    val name: String = entry.page.locations(location).name
  }

  def entry(page: ShopPage, ctx: ShopContext, first: Item.ID => Boolean = _ => false): Entry =
    Entry(page, note = None, first, () => ctx.navigation.open(View.OfShop(page.id)))

  /** Buttons to choose between a list and its map */
  def switch(visit: Visit): L.Span =
    L.span(
      L.cls(ShopStyles.segments),
      L.role("group"),
      L.aria.label("Show as"),
      List(false -> "List", true -> "Map").map((isMap, label) =>
        L.button(
          L.cls(Card.Styles.segment, ShopStyles.segment),
          L.tpe("button"),
          label,
          L.aria.pressed <-- visit.showsMap.signal.map(shown => (shown == isMap).toString),
          L.onClick.mapTo(isMap) --> visit.showsMap.writer
        )
      )
    )

  /** The list, or the map in its place */
  def orList(visit: Visit, entries: Signal[List[Entry]], ctx: ShopContext)(list: => L.HtmlElement): L.Modifier[L.HtmlElement] =
    L.child <-- visit.showsMap.signal.distinct.map(if (_) ShopMap(entries, visit, ctx) else list)

  def apply(entries: Signal[List[Entry]], visit: Visit, ctx: ShopContext): L.Div =
    PinnedMap[Spot](
      entries.map(_.distinctBy(_.page.id).flatMap(entry =>
        entry.page.locations.zipWithIndex.flatMap((location, index) =>
          location.point.map(point => Spot(entry, index) -> WorldPoint(point.x, point.y, point.plane))
        )
      )),
      Signal.combine(ctx.steps, ctx.navigation.showSteps.signal).map((steps, all) =>
        if (all) steps else steps.filter(_.isHere)
      ),
      visit.mapPosition,
      label = {
        case Seq(only) => s"${only.entry.page.name}, ${only.name}"
        case spots => s"${spots.size.withCommas} shops"
      },
      describe = {
        case Seq(only) => describe(only, ctx)
        case spots => names(spots.map(_.entry.page.name).distinct)
      },
      onPick = (spots, event) => spots match {
        case Seq(only) => open(only, ctx)
        case several => choose(several, event, ctx)
      },
      ctx.tooltip,
      footer = L.label(
        L.cls(Styles.showSteps),
        L.input(
          L.tpe("checkbox"),
          L.controlled(L.checked <-- ctx.navigation.showSteps.signal, L.onInput.mapToChecked --> ctx.navigation.showSteps.writer)
        ),
        "Show my steps"
      )
    )

  private def open(spot: Spot, ctx: ShopContext): Unit = {
    ctx.navigation.chooseLocation(spot.entry.page, spot.location)
    spot.entry.open()
  }

  /** Shops too close together to have pins of their own */
  private def choose(spots: Seq[Spot], event: dom.MouseEvent, ctx: ShopContext): Unit =
    ctx.contextMenu.openAt(
      () => ContextMenuList.from(spots.map(spot =>
        ContextMenuList.Item(spot.entry.page.name, Button(_.handled --> { _ =>
          ctx.contextMenu.close()
          open(spot, ctx)
        }))
      )),
      event.pageX,
      event.pageY
    )

  private val mostNames = 8

  private def names(all: Seq[String]): L.Div = {
    val shown = if (all.sizeIs > mostNames) all.take(mostNames - 1) else all
    L.div(
      shown.map(name => L.div(name)),
      Option.when(shown.sizeIs < all.size)(L.div(s"and ${(all.size - shown.size).withCommas} more"))
    )
  }

  private val mostItems = 12

  private def describe(spot: Spot, ctx: ShopContext): L.Div = {
    val page = spot.entry.page
    val items = ctx.catalogue.itemsOf(page).sortBy(!spot.entry.first(_)).map(ctx.item)
    val shown = if (items.sizeIs > mostItems) items.take(mostItems - 1) else items
    L.div(
      L.strong(page.name),
      L.div(spot.name),
      spot.entry.note.map(note => L.div(note)),
      L.div(L.cls(Styles.stockCount), ShopText.count(items.size, "item")),
      L.div(
        L.cls(Styles.stockNames),
        shown.map(item => L.div(L.cls(Styles.stockName), ItemPicture.inline(item), L.span(item.fullName))),
        Option.when(shown.sizeIs < items.size)(
          L.div(L.cls(Styles.stockName), s"and ${(items.size - shown.size).withCommas} more")
        )
      )
    )
  }

  @js.native @JSImport("/styles/planning/player/shop/shopMap.module.css", JSImport.Default)
  private object Styles extends js.Object {
    val showSteps: String = js.native
    val stockCount: String = js.native
    val stockNames: String = js.native
    val stockName: String = js.native
  }
}
