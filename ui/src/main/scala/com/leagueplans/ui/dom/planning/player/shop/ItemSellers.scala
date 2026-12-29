package com.leagueplans.ui.dom.planning.player.shop

import com.leagueplans.common.model.{Item, Shop, ShopCurrency, ShopPricing}
import com.leagueplans.ui.dom.planning.player.card.Card
import com.leagueplans.ui.dom.planning.player.item.AmountStepKeys
import com.leagueplans.ui.dom.planning.player.shop.ShopNavigation.Visit
import com.leagueplans.ui.model.plan.ItemQuantity
import com.leagueplans.ui.model.player.Player
import com.leagueplans.ui.model.player.item.BankSpace
import com.leagueplans.ui.model.player.shop.ShopCatalogue.Seller
import com.leagueplans.uicommon.dom.form.SelectOnClick
import com.leagueplans.uicommon.utils.scala.IntOps.withCommas
import com.raquo.airstream.core.Signal
import com.raquo.laminar.api.{L, StringSeqValueMapper, eventPropToProcessor, nodeOptionToModifier, seqToModifier, textToTextNode}

import scala.scalajs.js
import scala.scalajs.js.annotation.JSImport

/** Where to buy an item: the shops that sell it, and what each charges for the amount that's wanted */
object ItemSellers {
  /** @param table which of the shop's stock tables the offer is from
    * @param note which stock it is, for a shop with several */
  final case class Offer(seller: Seller, table: Shop, note: Option[String], quote: ShopPricing.Quote)

  private val shown = 8

  def apply(itemID: Item.ID, visit: Visit, player: Signal[Player], ctx: ShopContext): L.Div = {
    val item = ctx.item(itemID)
    val amount = visit.amount.signal
      .map(count)
      // What's being typed keeps the last amount on show until it makes sense
      .scanLeft(_.getOrElse(1))((last, next) => next.getOrElse(last))
      .distinct
    val offers = amount.map(quotes(itemID, _, ctx))
    val sorted = Signal.combine(offers, visit.cheapestFirst.signal).map(sort)

    L.div(
      L.cls(ShopStyles.page),
      L.div(
        L.cls(Styles.itemHeader),
        ItemPicture.full(item),
        L.div(
          L.h4(item.fullName),
          L.span(L.cls(ShopStyles.detail), L.text <-- player.map(held(itemID, _)).distinct.map(have))
        ),
        L.label(
          L.cls(Styles.amount),
          "Amount",
          L.input(
            L.cls(Card.Styles.number, Styles.number),
            L.tpe("text"),
            L.inputMode("numeric"),
            L.controlled(L.value <-- visit.amount.signal, L.onInput.mapToValue --> visit.amount.writer),
            SelectOnClick(),
            AmountStepKeys(visit.amount.writer)
          )
        )
      ),
      L.div(
        L.cls(ShopStyles.listHeader),
        L.h5(s"Sold by ${ShopText.count(ctx.catalogue.shopsSelling(itemID), "shop")}"),
        L.span(
          L.cls(Styles.listOptions),
          // The map has no order
          L.child.maybe <-- Signal.combine(offers, visit.showsMap.signal)
            .map((offers, isMap) => !isMap && offers.map(_.quote.times).distinct.sizeIs > 1)
            .distinct
            .map(Option.when(_)(order(visit, ctx))),
          ShopMap.switch(visit)
        )
      ),
      ShopMap.orList(visit, sorted.map(_.map(entry(_, visit, ctx))), ctx)(
        L.div(
          L.cls(ShopStyles.scroller),
          L.div(
            L.cls(ShopStyles.rows),
            L.children <-- sorted.flatMapSwitch(ShopRow.shownOf(_, shown, visit.showAll)(row(_, visit, ctx)))
          ),
          L.child <-- offers.map(_.size).distinct.map(size =>
            L.div(ShopRow.showAllButton(size, shown, "options", visit.showAll))
          )
        )
      )
    )
  }

  private def quotes(item: Item.ID, amount: Int, ctx: ShopContext): List[Offer] =
    ctx.catalogue.sellers(item).toList.map { seller =>
      Offer(
        seller,
        // A shop's usual stock, where it's one of those that sell the item on these terms
        seller.tables.find(seller.page.usual.contains).getOrElse(seller.tables.head),
        note(seller),
        ShopPricing.quote(seller.line, amount, perRefresh = None, arrivalStock = None, ctx.refresh)
      )
    }

  /** Which of a shop's stock tables have the offer, unless they all do */
  private[shop] def note(seller: Seller): Option[String] = {
    val all = seller.page.tables
    if (seller.tables.size == all.size) None
    else StockChoice.tiers(seller.page) match {
      case Some(tiers) =>
        tiers.find(tier => seller.tables.exists(_.id == tier.table)).map(tier =>
          if (seller.tables.sizeIs > 1 && tier != tiers.find(_.goods == tier.goods).get) s"From ${tier.progress}" else tier.progress
        )
      case None => Some(ShopText.list(seller.tables.map(ShopText.tableLabel)))
    }
  }

  /** Prices in other currencies can't be compared with coins, so they come after */
  private[shop] def sort(offers: List[Offer], cheapestFirst: Boolean): List[Offer] = {
    def currency(offer: Offer): String =
      ShopText.inOrder(offer.quote.total).map(_._1).filterNot(_ == ShopCurrency.OfItem(BankSpace.coins)).mkString
    def cost(offer: Offer): Long = ShopText.inOrder(offer.quote.total).headOption.fold(0L)(_._2)
    offers.sortBy(offer =>
      if (cheapestFirst) (currency(offer), cost(offer), offer.quote.times.toLong)
      else (currency(offer), offer.quote.times.toLong, cost(offer))
    )
  }

  private def order(visit: Visit, ctx: ShopContext): L.Span =
    L.span(
      L.cls(ShopStyles.segments),
      L.role("group"),
      L.aria.label("Order"),
      List(true -> "Cheapest", false -> ShopText.fewestTimes(ctx.refresh)).map((cheapest, label) =>
        L.button(
          L.cls(Card.Styles.segment, ShopStyles.segment),
          L.tpe("button"),
          label,
          L.aria.pressed <-- visit.cheapestFirst.signal.map(_ == cheapest).map(_.toString),
          L.onClick.mapTo(cheapest) --> visit.cheapestFirst.writer
        )
      )
    )

  private def entry(offer: Offer, visit: Visit, ctx: ShopContext): ShopMap.Entry =
    ShopMap.Entry(
      offer.seller.page,
      Some(s"${ShopText.total(offer.quote.total, ctx.cache)} · ${ShopText.times(offer.quote.times, ctx.refresh)}"),
      _ == offer.seller.line.item,
      () => open(offer, visit, ctx)
    )

  /** Opens the shop with the card ready for the amount */
  private def open(offer: Offer, visit: Visit, ctx: ShopContext): Unit = {
    val page = offer.seller.page
    if (page.tables.sizeIs > 1) ctx.navigation.chooseStock(page, offer.table.id)
    ctx.navigation.openAt(page.id, offer.seller.line.item, count(visit.amount.now()))
  }

  private def row(offer: Offer, visit: Visit, ctx: ShopContext): L.Div = {
    val page = offer.seller.page
    L.div(
      L.cls(ShopStyles.row, Styles.offer),
      L.div(
        L.button(
          L.cls(ShopStyles.rowName),
          L.tpe("button"),
          page.name,
          L.onClick --> (_ => open(offer, visit, ctx))
        ),
        L.div(L.cls(ShopStyles.detail), ShopRow.locations(page, ctx), s" · ${ShopText.stock(offer.seller.line).toLowerCase}"),
        offer.note.map(note => L.div(L.cls(Styles.offerNote), note))
      ),
      L.div(
        L.cls(Styles.total),
        PriceElement(offer.quote.total, ctx.cache),
        L.div(L.cls(ShopStyles.detail), ShopText.times(offer.quote.times, ctx.refresh))
      )
    )
  }

  private def count(text: String): Option[Int] =
    ItemQuantity.parse(text).toOption.collect { case ItemQuantity.Exact(n) => n }

  private def held(item: Item.ID, player: Player): Int =
    player.depositories.values.map(depository =>
      depository.contents.collect { case ((id, _), n) if id == item => n }.sum
    ).sum

  private def have(n: Int): String =
    if (n <= 0) "You have none" else s"You have ${n.withCommas}"

  @js.native @JSImport("/styles/planning/player/shop/itemSellers.module.css", JSImport.Default)
  private object Styles extends js.Object {
    val itemHeader: String = js.native
    val amount: String = js.native
    val number: String = js.native
    val listOptions: String = js.native
    val offer: String = js.native
    val offerNote: String = js.native
    val total: String = js.native
  }
}
