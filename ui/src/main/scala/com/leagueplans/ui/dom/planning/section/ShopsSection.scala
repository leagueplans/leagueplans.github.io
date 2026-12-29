package com.leagueplans.ui.dom.planning.section

import com.leagueplans.common.model.Shop
import com.leagueplans.ui.dom.planning.map.PinnedMap.Landmark
import com.leagueplans.ui.dom.planning.player.shop.ShopNavigation.{View, Visit}
import com.leagueplans.ui.dom.planning.player.shop.{ItemSellers, ShopBuying, ShopContext, ShopElement, ShopHome, ShopInventory, ShopMap, ShopNavigation, ShopRow, ShopStyles, ShopText}
import com.leagueplans.ui.model.plan.Effect
import com.leagueplans.ui.model.player.shop.{Purchases, ShopPage}
import com.leagueplans.uicommon.facades.floatingui.Placement
import com.leagueplans.uicommon.facades.fontawesome.freesolid.FreeSolid
import com.leagueplans.uicommon.utils.laminar.FontAwesome
import com.leagueplans.uicommon.wrappers.floatingui.FloatingConfig
import com.raquo.airstream.core.Signal
import com.raquo.laminar.api.{L, StringSeqValueMapper, eventPropToProcessor, textToTextNode}

import scala.scalajs.js
import scala.scalajs.js.annotation.JSImport

/** Every shop in the game: finding one by its kind, its location, or what it sells, and what it
  * charges. The inventory sits beside it, and goes beneath it in a narrow section.
  *
  * Drafts: the search, the page that's open, and the choices made on it don't depend on the focused
  * step, so they're kept when the focus changes.
  */
object ShopsSection {
  def apply(ctx: SectionContext): L.Div = {
    val navigation = ctx.shopNavigation
    var section = Option.empty[L.Div]
    val buying = ShopBuying(ctx, () => section.map(_.ref))
    val steps = Signal.combine(ctx.forester.signal, ctx.focusID).map((forest, focus) =>
      forest.toList.flatMap(forest.nodes.get).flatMap(step =>
        step.location.map(Landmark(step.description, _, isHere = focus.contains(step.id)))
      )
    ).distinct
    val shops = ctx.settings.map(settings => (settings.shopRefresh, settings.shopMode)).distinct.map((refresh, mode) =>
      ShopContext(Purchases(ctx.cache.shops, refresh, mode), ctx.cache, navigation, buying, ctx.tooltip, ctx.contextMenu, steps)
    )
    val used = ctx.forester.signal.map(forest =>
      forest.toList.flatMap(forest.nodes.get).flatMap(_.directEffects.underlying).collect {
        case buy: Effect.BuyFromShop => ctx.cache.shops.get(buy.shop).fold(buy.shop)(_.id)
      }.distinct
    ).distinct

    val element = L.div(
      L.cls(Styles.section),
      L.div(
        L.cls(Styles.layout),
        L.div(
          L.cls(PanelStyles.panel, Styles.shops),
          searchBox(navigation, ctx),
          L.child.maybe <-- Signal.combine(navigation.previous, navigation.query).map((previous, query) =>
            previous.map(visit => backLink(visit, query, navigation, ctx))
          ),
          L.child <-- Signal.combine(shops, navigation.current).map((shops, visit) =>
            page(visit, used, shops, ctx).amend(keepScroll(visit))
          )
        ),
        ShopInventory(ctx).amend(L.cls(Styles.inventory))
      )
    )
    section = Some(element)
    element
  }

  private def page(visit: Visit, used: Signal[List[Shop.ID]], shops: ShopContext, ctx: SectionContext): L.Div =
    visit.view match {
      case View.Home => ShopHome(visit, used, shops)
      case View.OfKind(kind) => group(kind, ShopHome.ofKind(kind, shops), visit, shops)
      case View.InRegion(region) => group(region, shops.catalogue.pages.filter(_.regions.contains(region)), visit, shops)
      case View.SellersOf(item) => ItemSellers(item, visit, ctx.playerAtInsertion, shops)
      case View.OfShop(id) =>
        shops.catalogue.pages.find(_.id == id).fold(
          L.div(L.p(L.cls(ShopStyles.empty), "This shop is no longer in the game."))
        )(ShopElement(_, shops))
    }

  private def group(name: String, pages: Vector[ShopPage], visit: Visit, shops: ShopContext): L.Div =
    L.div(
      L.cls(ShopStyles.page),
      L.div(L.cls(ShopStyles.listHeader), L.h4(name), L.span(L.cls(Styles.listCount), ShopText.count(pages.size, "shop")), ShopMap.switch(visit)),
      ShopMap.orList(visit, Signal.fromValue(pages.toList.map(ShopMap.entry(_, shops))), shops)(
        L.div(L.cls(ShopStyles.scroller), ShopRow.list(pages.toList, shops, visit.showAll))
      )
    )

  /** Leaves a page's list where it was when it's come back to */
  private def keepScroll(visit: Visit): L.Modifier[L.Div] =
    L.onMountUnmountCallback[L.Div](
      mount = page => {
        val scroller = page.thisNode.ref.querySelector(s".${ShopStyles.scroller}")
        if (scroller != null) scroller.scrollTop = visit.scrolledTo
      },
      unmount = page => {
        val scroller = page.ref.querySelector(s".${ShopStyles.scroller}")
        if (scroller != null) visit.scrolledTo = scroller.scrollTop
      }
    )

  private def searchBox(navigation: ShopNavigation, ctx: SectionContext): L.Div = {
    // It has nowhere to go from the front page. It stays, so that the box beside it doesn't move.
    val isHome = Signal.combine(navigation.current, navigation.query).map((visit, query) =>
      visit.view == View.Home && query.isEmpty
    ).distinct

    L.div(
      L.cls(Styles.search),
      L.button(
        L.cls(Styles.home),
        L.tpe("button"),
        L.aria.label("All shops"),
        FontAwesome.icon(FreeSolid.faStore),
        L.disabled <-- isHome,
        L.onClick --> (_ => navigation.home()),
        ctx.tooltip.register(L.span("All shops"), FloatingConfig.basicTooltip(Placement.bottom), suppressed = isHome)
      ),
      L.input(
        L.cls(Styles.searchInput),
        L.tpe("search"),
        L.placeholder("Search shops and items"),
        L.aria.label("Search shops and items"),
        L.controlled(L.value <-- navigation.query, L.onInput.mapToValue --> (navigation.search(_)))
      )
    )
  }

  private def backLink(visit: Visit, query: String, navigation: ShopNavigation, ctx: SectionContext): L.Button = {
    val name = visit.view match {
      case View.Home => if (query.trim.isEmpty) "All shops" else s"Results for “${query.trim}”"
      case View.OfKind(kind) => kind
      case View.InRegion(region) => region
      case View.SellersOf(item) => ctx.cache.items(item).fullName
      case View.OfShop(id) => ctx.cache.shops.all.find(_.pageID == id).fold("Shop")(_.name)
    }
    L.button(
      L.cls(Styles.back),
      L.tpe("button"),
      s"‹ $name",
      L.onClick --> (_ => navigation.back())
    )
  }

  @js.native @JSImport("/styles/planning/section/shopsSection.module.css", JSImport.Default)
  private object Styles extends js.Object {
    val section: String = js.native
    val layout: String = js.native
    val shops: String = js.native
    val inventory: String = js.native
    val listCount: String = js.native
    val search: String = js.native
    val home: String = js.native
    val searchInput: String = js.native
    val back: String = js.native
  }

  @js.native @JSImport("/styles/planning/shared/player/panel.module.css", JSImport.Default)
  private object PanelStyles extends js.Object {
    val panel: String = js.native
  }
}
