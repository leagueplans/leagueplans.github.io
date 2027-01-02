package com.leagueplans.ui.dom.planning.player.shop

import com.leagueplans.common.model.{Item, Shop}
import com.leagueplans.ui.dom.planning.player.shop.ShopNavigation.{HomeTab, View, Visit}
import com.leagueplans.ui.model.player.shop.{ShopPage, ShopSearch}
import com.leagueplans.uicommon.utils.scala.IntOps.withCommas
import com.raquo.airstream.core.Signal
import com.raquo.laminar.api.{L, eventPropToProcessor, nodeOptionToModifier, seqToModifier, textToTextNode}

import scala.scalajs.js
import scala.scalajs.js.annotation.JSImport

/** The front page, for browsing shops, and the results of a search, which take its place */
object ShopHome {
  private val itemsShown = 30

  /** @param used the shops that the plan buys from */
  def apply(visit: Visit, used: Signal[List[Shop.ID]], ctx: ShopContext): L.Div =
    L.div(
      L.cls(ShopStyles.page),
      L.child <-- ctx.navigation.query.map(_.trim).distinct.map(query =>
        if (query.isEmpty) browse(visit, used, ctx) else results(query, visit, ctx)
      )
    )

  private def browse(visit: Visit, used: Signal[List[Shop.ID]], ctx: ShopContext): L.Div = {
    val inPlan = used.map(_.flatMap(ctx.catalogue.page).distinct).distinct
    val tab = Signal.combine(ctx.navigation.homeTab.signal, inPlan.map(_.nonEmpty)).map {
      case (Some(HomeTab.InPlan), false) => HomeTab.Kind
      case (Some(tab), _) => tab
      case (None, anyInPlan) => if (anyInPlan) HomeTab.InPlan else HomeTab.Kind
    }.distinct

    L.div(
      L.cls(ShopStyles.page),
      ShopTabs(
        ctx.navigation.homeTab.writer.contramap[HomeTab](Some(_)),
        tab,
        first = ShopTabs.Tab(HomeTab.InPlan, "In this plan", inPlan.map(shops => Some(shops.size))),
        byShop = List(
          ShopTabs.Tab(HomeTab.Kind, "Kind", Signal.fromValue(None)),
          ShopTabs.Tab(HomeTab.Location, "Location", Signal.fromValue(None))
        )
      ),
      L.div(
        L.cls(ShopStyles.scroller),
        L.child <-- tab.flatMapSwitch {
          case HomeTab.InPlan => inPlan.map(ShopRow.list(_, ctx, visit.showAll))
          case HomeTab.Kind => Signal.fromValue(kinds(ctx))
          case HomeTab.Location => Signal.fromValue(regions(ctx))
        }
      )
    )
  }

  private val otherKinds = "Other"

  def ofKind(kind: String, ctx: ShopContext): Vector[ShopPage] =
    ctx.catalogue.pages.filter(page => if (kind == otherKinds) page.kinds.isEmpty else page.kinds.contains(kind))

  private def kinds(ctx: ShopContext): L.Div =
    groups(
      ctx.catalogue.pages.flatMap(page => if (page.kinds.isEmpty) List(otherKinds) else page.kinds),
      last = otherKinds,
      View.OfKind(_),
      kind => pictures.get(kind).flatMap(ctx.cache.items.get),
      ctx
    )

  private def regions(ctx: ShopContext): L.Div =
    groups(ctx.catalogue.pages.flatMap(_.regions), last = "Elsewhere", View.InRegion(_), _ => None, ctx)

  /** A tile for each group, from the one with the most shops */
  private def groups(
    names: Seq[String],
    last: String,
    toView: String => View,
    pictureOf: String => Option[Item],
    ctx: ShopContext
  ): L.Div =
    L.div(
      L.cls(ShopStyles.tiles),
      names.groupMapReduce(identity)(_ => 1)(_ + _).toList
        .sortBy((name, count) => (name == last, -count, name))
        .map((name, count) =>
          L.button(
            L.cls(ShopStyles.tile),
            L.tpe("button"),
            pictureOf(name).map(ItemPicture.small),
            L.div(
              L.cls(ShopStyles.tileText),
              L.span(L.cls(ShopStyles.wrappingName), name),
              L.span(L.cls(ShopStyles.detail), ShopText.count(count, "shop"))
            ),
            L.onClick --> (_ => ctx.navigation.open(toView(name)))
          )
        )
    )

  private def results(query: String, visit: Visit, ctx: ShopContext): L.Div = {
    val found = ctx.search(query)
    val tab = ctx.navigation.resultTab.signal.map(_.filter(found.count(_) > 0).getOrElse(found.closest)).distinct
    def countOf(tab: ShopSearch.Tab): Signal[Option[Int]] = Signal.fromValue(Some(found.count(tab)))

    if (found.isEmpty)
      L.div(L.p(L.cls(ShopStyles.empty), s"No shop or item matches “$query”."))
    else
      L.div(
        L.cls(ShopStyles.page),
        ShopTabs(
          ctx.navigation.resultTab.writer.contramap[ShopSearch.Tab](Some(_)),
          tab,
          first = ShopTabs.Tab(ShopSearch.Tab.Items, "Items", countOf(ShopSearch.Tab.Items)),
          byShop = List(ShopSearch.Tab.Name, ShopSearch.Tab.Location, ShopSearch.Tab.Kind)
            .map(tab => ShopTabs.Tab(tab, tab.toString, countOf(tab)))
        ),
        L.child <-- tab.map {
          case ShopSearch.Tab.Items => L.div(L.cls(ShopStyles.scroller), itemTiles(found.items, visit, ctx))
          case tab =>
            val shops = found.shops(tab)
            L.div(
              L.cls(ShopStyles.page),
              L.p(L.cls(Styles.summary), s"${ShopText.count(shops.size, "shop")} ${reason(tab)}"),
              L.div(
                L.cls(ShopStyles.scroller),
                ShopRow.list(
                  shops.toList,
                  ctx,
                  visit.showAll,
                  query,
                  first = found.items.map(_.id).toSet,
                  note = ShopRow.matchedKind(query)
                )
              )
            )
        }
      )
  }

  private def reason(tab: ShopSearch.Tab): String =
    tab match {
      case ShopSearch.Tab.Name => "with a matching name"
      case ShopSearch.Tab.Location => "in a matching location"
      case ShopSearch.Tab.Kind => "of a matching kind"
      case ShopSearch.Tab.Items => ""
    }

  private def itemTiles(items: Vector[Item], visit: Visit, ctx: ShopContext): L.Div =
    L.div(
      L.div(
        L.cls(ShopStyles.tiles),
        L.children <-- visit.showAll.signal.map(all =>
          (if (all) items else items.take(itemsShown)).toList.map(item =>
            L.button(
              L.cls(ShopStyles.tile),
              L.tpe("button"),
              ItemPicture.full(item),
              L.div(
                L.cls(ShopStyles.tileText),
                L.span(L.cls(ShopStyles.tileName), item.fullName),
                L.span(L.cls(ShopStyles.detail), sellers(item, ctx))
              ),
              L.title(item.fullName),
              L.onClick --> (_ => ctx.navigation.open(viewOf(item, ctx)))
            )
          )
        )
      ),
      ShopRow.showAllButton(items.size, itemsShown, "items", visit.showAll)
    )

  private def sellers(item: Item, ctx: ShopContext): String =
    ctx.catalogue.shopsSelling(item.id) match {
      case 1 => ctx.catalogue.sellers(item.id).head.page.name
      case shops => s"${shops.withCommas} shops"
    }

  /** There's nothing to compare if only one shop sells it */
  private def viewOf(item: Item, ctx: ShopContext): View =
    ctx.catalogue.sellers(item.id).map(_.page.id).distinct match {
      case Vector(only) => View.OfShop(only)
      case _ => View.SellersOf(item.id)
    }

  /** An item that's typical of each kind of shop */
  private val pictures: Map[String, Item.ID] = Map(
    "General stores" -> Item.ID(7568), // Pot
    "Farming" -> Item.ID(7821), // Rake
    "Pubs" -> Item.ID(1149), // Beer
    "Food and cooking" -> Item.ID(1839), // Bread
    "Rewards" -> Item.ID(111), // Abyssal pearls
    "Melee weapons" -> Item.ID(9907), // Steel scimitar
    "Mining" -> Item.ID(5665), // Iron pickaxe
    "Clothes, silk, and fur" -> Item.ID(9186), // Silk
    "Armour" -> Item.ID(9898), // Steel platebody
    "Skill capes" -> Item.ID(846), // Attack cape
    "Magic" -> Item.ID(4267), // Fire rune
    "Archery" -> Item.ID(9029), // Shortbow
    "Fishing" -> Item.ID(4312), // Fishing rod
    "Crafting" -> Item.ID(6951), // Needle
    "Team capes" -> Item.ID(10256), // Team-1 cape
    "Herblore" -> Item.ID(10999), // Vial of water
    "Hunter" -> Item.ID(1214), // Bird snare
    "Slayer" -> Item.ID(4015), // Enchanted gem
    "Woodcutting" -> Item.ID(8386), // Rune axe
    "Construction" -> Item.ID(8733) // Saw
  )

  @js.native @JSImport("/styles/planning/player/shop/shopHome.module.css", JSImport.Default)
  private object Styles extends js.Object {
    val summary: String = js.native
  }
}
