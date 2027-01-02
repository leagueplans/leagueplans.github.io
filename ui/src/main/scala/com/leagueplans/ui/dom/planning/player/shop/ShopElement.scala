package com.leagueplans.ui.dom.planning.player.shop

import com.leagueplans.common.model.{Shop, ShopLine}
import com.leagueplans.ui.dom.planning.map.PinMap
import com.leagueplans.ui.dom.planning.player.card.Card
import com.leagueplans.ui.model.plan.WorldPoint
import com.leagueplans.ui.model.player.shop.ShopPage
import com.leagueplans.uicommon.dom.form.Select
import com.raquo.airstream.core.{Observer, Signal}
import com.raquo.laminar.api.{L, seqToModifier, textToTextNode}

import scala.scalajs.js
import scala.scalajs.js.annotation.JSImport

/** A shop: where it is, how its prices and stock work, and what it sells */
object ShopElement {
  def apply(page: ShopPage, ctx: ShopContext): L.Div = {
    val stock = ctx.navigation.stockOf(page)
    L.div(
      L.cls(ShopStyles.page),
      header(page, stock, ctx),
      L.div(
        L.cls(ShopStyles.scroller),
        L.children <-- stock.map {
          case Some(table) => contents(table, page, ctx)
          case None => List(L.p(L.cls(ShopStyles.empty), s"Choose ${StockChoice.whatToChoose(page)} to see what's in stock."))
        }
      )
    )
  }

  private def header(page: ShopPage, stock: Signal[Option[Shop]], ctx: ShopContext): L.Div = {
    val location = ctx.navigation.locationOf(page).map(index => page.locations.lift(index).orElse(page.locations.headOption))
    L.div(
      L.cls(Styles.header),
      L.div(
        L.cls(Styles.summaryColumn),
        L.div(L.cls(Styles.title), L.h4(page.name), wikiLink(page)),
        L.dl(
          L.cls(Styles.facts),
          fact("Location", L.child <-- stock.map(page.locationsOf).distinct.map(locations(_, page, ctx))),
          // How the stock works, once it's known which it is
          L.children <-- stock.map(_.toList.flatMap(table => pricingFacts(ctx.catalogue.stock(table), ctx))),
          L.when(page.tables.sizeIs > 1)(StockChoice(page, stock, ctx))
        )
      ),
      L.child.maybe <-- location.map(_.flatMap(_.point)).distinct.map(_.map(point =>
        PinMap(WorldPoint(point.x, point.y, point.plane)).amend(
          L.cls(Styles.map),
          L.role("img"),
          L.aria.label(s"Map around ${page.name}")
        )
      ))
    )
  }

  private def pricingFacts(lines: Iterable[ShopLine], ctx: ShopContext): List[L.Node] = {
    val (name, value) = ShopText.priceRise(lines)
    fact(name, value) ++
      // A shop that never runs out has nothing to restock
      (if (lines.exists(_.stock.nonEmpty)) fact("Restocks", ShopText.restocks(ctx.refresh)) else List.empty)
  }

  /** A row of the facts */
  def fact(name: String, value: L.Modifier[L.HtmlElement]): List[L.HtmlElement] =
    List(L.dt(name), L.dd(value))

  /** With several locations, a menu that chooses which one the map shows
    *
    * @param available where the shop has the stock being shown, with their indices
    */
  private def locations(available: List[(Shop.Location, Int)], page: ShopPage, ctx: ShopContext): L.Span =
    if (available.sizeIs <= 1)
      L.span(available.headOption.fold("Unknown")(_._1.name))
    else {
      val chosen = ctx.navigation.locationOf(page)
      L.span(
        L.cls(Styles.locations),
        Select.dropdown[Int](
          Signal.fromValue(List(Select.Group(None, numbered(available.map(_._1.name)).zip(available).map { case (name, (_, index)) => Select.Opt(index, name) }))),
          chosen,
          Observer(ctx.navigation.chooseLocation(page, _)),
          ariaLabel = Some("Which location to show on the map")
        ).amend(L.cls(Styles.locationMenu)),
        L.span(L.cls(Styles.locationCount), L.text <-- chosen.map(index => s"${available.indexWhere(_._2 == index) + 1} of ${available.size}"))
      )
    }

  /** Tells apart locations with the same name, as a menu's options must differ */
  private[shop] def numbered(names: List[String]): List[String] =
    names.zipWithIndex.map { (name, index) =>
      if (names.count(_ == name) == 1) name else s"$name (${names.take(index + 1).count(_ == name)})"
    }

  private def wikiLink(page: ShopPage): L.Anchor =
    L.a(
      L.cls(Styles.wikiLink),
      L.href(wikiURL(page)),
      L.target("_blank"),
      L.rel("noopener noreferrer"),
      L.img(L.src(Card.wikiIcon), L.alt("")),
      "Wiki"
    )

  private def wikiURL(page: ShopPage): String =
    s"https://oldschool.runescape.wiki/?curid=${page.id}"

  private def contents(table: Shop, page: ShopPage, ctx: ShopContext): List[L.HtmlElement] = {
    val (limited, usual) = ctx.catalogue.stock(table).partition(_.modes.nonEmpty)
    val heading = limited.headOption.flatMap(_.modes.headOption).fold("")(mode => s"Only in ${mode.wikiLabel}")
    group(Option.when(limited.nonEmpty)(heading), limited, table, ctx) ++
      group(Option.when(limited.nonEmpty)("Usual stock"), usual, table, ctx) ++
      Option.when(limited.isEmpty && usual.isEmpty)(L.p(L.cls(ShopStyles.empty), "This shop sells nothing in this game mode.")) ++
      Option.when(table.omittedTrades > 0)(
        L.p(
          L.cls(Styles.omitted),
          s"${ShopText.omittedTrades(table.omittedTrades)}. ",
          L.a(L.href(wikiURL(page)), L.target("_blank"), L.rel("noopener noreferrer"), "See them on the wiki")
        )
      )
  }

  private def group(heading: Option[String], lines: Seq[ShopLine], table: Shop, ctx: ShopContext): List[L.HtmlElement] =
    if (lines.isEmpty) List.empty
    else
      heading.map(L.h5(L.cls(Styles.groupHeading), _)).toList :+
        L.div(
          L.cls(ShopStyles.tiles),
          L.cls(Styles.wideTiles) := lines.exists(StockTile.firstTotal(_).sizeIs > 1),
          lines.map(StockTile(_, table, ctx)).toList
        )

  @js.native @JSImport("/styles/planning/player/shop/shopElement.module.css", JSImport.Default)
  private object Styles extends js.Object {
    val header: String = js.native
    val summaryColumn: String = js.native
    val title: String = js.native
    val facts: String = js.native
    val map: String = js.native
    val locations: String = js.native
    val locationMenu: String = js.native
    val locationCount: String = js.native
    val wikiLink: String = js.native
    val omitted: String = js.native
    val groupHeading: String = js.native
    val wideTiles: String = js.native
  }
}
