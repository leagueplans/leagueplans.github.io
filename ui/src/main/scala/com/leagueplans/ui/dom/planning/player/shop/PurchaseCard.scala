package com.leagueplans.ui.dom.planning.player.shop

import com.leagueplans.common.model.{Shop, ShopCurrency, ShopLine, ShopPricing, ShopRefresh}
import com.leagueplans.ui.dom.planning.player.card.Card
import com.leagueplans.ui.dom.planning.player.item.AmountStepKeys
import com.leagueplans.ui.dom.planning.player.item.card.ItemCardParts
import com.leagueplans.ui.dom.planning.player.shop.ShopBuying.Bought
import com.leagueplans.ui.model.plan.ItemQuantity
import com.leagueplans.ui.model.player.Player
import com.leagueplans.ui.model.player.shop.{PurchaseDraft, PurchaseSplits}
import com.leagueplans.uicommon.dom.Popover
import com.leagueplans.uicommon.dom.form.SelectOnClick
import com.leagueplans.uicommon.utils.scala.IntOps.withCommas
import com.raquo.airstream.core.{Observer, Signal}
import com.raquo.airstream.state.Var
import com.raquo.laminar.api.{L, StringSeqValueMapper, enrichSource, eventPropToProcessor, nodeOptionToModifier, seqToModifier, textToTextNode}

import scala.scalajs.js
import scala.scalajs.js.annotation.JSImport

/** Buys an item from a shop in the focused step: how many, and how many each time the shop is full,
  * with what each way of splitting the purchase up costs */
object PurchaseCard {
  private val amountID = "purchase-amount"
  private val arrivalID = "purchase-arrival"
  private val quickAmounts = List(1, 5, 10, 50)

  /** What's been entered. An amount that's part-way through being typed leaves the last one in place. */
  private[shop] final class Entry(line: ShopLine, initialAmount: Int, initial: Option[Bought]) {
    val amountText: Var[String] = Var(initialAmount.toString)
    val arrivalText: Var[String] = Var("")
    /** The player's own amount each time, or blank if one of those suggested is chosen */
    val ownText: Var[String] = Var("")
    val perRefresh: Var[Option[Int]] = Var(None)
    val arrivalStock: Var[Option[Int]] = Var(None)

    val amount: Signal[Int] =
      amountText.signal.map(count).scanLeft(_.getOrElse(initialAmount))((last, next) => next.getOrElse(last)).distinct

    startFrom(initial)

    /** Takes on how a purchase is split up, to add to it */
    def startFrom(bought: Option[Bought]): Unit = {
      // Not read back from the Var, which only changes once the click that opens the card is dealt with
      val arrival = bought.flatMap(_.purchase.arrivalStock)
      perRefresh.set(bought.flatMap(_.purchase.perRefresh))
      arrivalStock.set(arrival)
      ownText.set("")
      arrivalText.set(arrival.orElse(line.stock).fold("")(_.toString))
    }
  }

  /** @param table the stock table that sells the item
    * @param chosen which of the step's purchases to add to, where there's more than one. It's none until
    *               one's picked, and the card adds to the last.
    */
  def apply(
    line: ShopLine,
    table: Shop,
    initialAmount: Option[Int],
    bought: Signal[List[Bought]],
    boughtNow: List[Bought],
    chosen: Var[Option[Int]],
    ctx: ShopContext,
    close: () => Unit
  ): L.Div = {
    val item = ctx.item(line.item)
    val bundle = ShopPricing.smallestBundle(line.pricing)
    val target = Signal.combine(bought, chosen.signal).map(pick).distinct
    val entry = Entry(line, initialAmount.fold(bundle)(n => ((n.max(1) - 1) / bundle + 1) * bundle), pick(boughtNow, chosen.now()))
    val draft = Signal.combine(entry.amount, entry.perRefresh.signal, entry.arrivalStock.signal, target).map(
      (amount, perRefresh, arrivalStock, target) =>
        PurchaseDraft(table.id, line, ctx.refresh, amount, perRefresh, arrivalStock, target.map(_.purchase))
    )

    L.div(
      L.cls(Card.Styles.card),
      L.role("dialog"),
      L.aria.label(s"Buy ${item.fullName}"),
      target.changes --> (entry.startFrom(_)),
      L.div(
        L.cls(Card.Styles.head),
        Popover.handle,
        L.div(L.cls(Card.Styles.icon), ItemPicture.full(item)),
        L.div(
          L.cls(Card.Styles.titles),
          L.div(L.cls(Card.Styles.name), s"Buy ${item.fullName}"),
          L.p(
            L.cls(Card.Styles.note, Styles.source),
            L.text <-- target.map(target =>
              val stock = PurchaseDraft.shelf(line, target.map(_.purchase), ctx.refresh).stock
              s"${table.name} · ${stock.fold("unlimited stock")(stock => s"${stock.withCommas} in stock")}"
            )
          ),
          Option.when(ctx.catalogue.page(table.id).exists(_.tables.sizeIs > 1))(
            L.p(L.cls(Card.Styles.note, Styles.source), ShopText.tableLabel(table))
          ),
          line.label.map(label => L.p(L.cls(Card.Styles.note, Styles.source), label))
        ),
        Card.closeButton(close)
      ),
      L.div(
        L.cls(Card.Styles.well),
        ItemCardParts.noFocusNotice(ctx.buying.add),
        L.child.maybe <-- bought.map(rows => Option.when(rows.sizeIs > 1)(rowChoice(rows, target, chosen, line, ctx))),
        arrival(line, entry, draft, ctx.refresh),
        amount(entry, target, bundle),
        L.children <-- Signal.combine(draft, ctx.buying.player, entry.amountText.signal).map((draft, player, text) =>
          amountNotes(draft, player, text, entry, ctx)
        ),
        price(line, entry, draft, ctx.buying.payer(target, ctx.purchases), ctx),
        Option.when(PurchaseSplits.mainCurrency(line).exists(isPoints))(
          L.p(L.cls(Card.Styles.note, Styles.plain), "Points aren't taken off anything.")
        ),
        buyButton(entry, draft, target, table, ctx, close)
      ),
      L.div(L.cls(Card.Styles.foot, Styles.foot), otherSellers(line, entry, ctx, close))
    )
  }

  def pick(bought: List[Bought], chosen: Option[Int]): Option[Bought] =
    chosen.flatMap(index => bought.find(_.index == index)).orElse(bought.lastOption)

  private def isPoints(currency: ShopCurrency): Boolean =
    currency match {
      case _: ShopCurrency.Points => true
      case _: ShopCurrency.OfItem => false
    }

  private def count(text: String): Option[Int] =
    ItemQuantity.parse(text).toOption.collect { case ItemQuantity.Exact(n) => n }

  private def numberBox(
    text: Signal[String],
    onText: Observer[String],
    mods: L.Modifier[L.Input]*
  ): L.Input =
    L.input(
      L.cls(Card.Styles.number),
      L.tpe("text"),
      L.inputMode("numeric"),
      L.controlled(L.value <-- text, L.onInput.mapToValue --> onText),
      SelectOnClick(),
      AmountStepKeys(onText),
      mods
    )

  private def rowChoice(
    rows: List[Bought],
    target: Signal[Option[Bought]],
    chosen: Var[Option[Int]],
    line: ShopLine,
    ctx: ShopContext
  ): L.Div =
    L.div(
      L.cls(Styles.rowChoice),
      L.role("group"),
      L.aria.label("Which row to add to"),
      L.span(L.cls(Card.Styles.label), "Add to which row?"),
      rows.map { row =>
        val quote = ShopPricing.quote(line, row.purchase.quantity, row.purchase.perRefresh, row.purchase.arrivalStock, ctx.refresh)
        L.button(
          L.cls(Styles.row),
          L.tpe("button"),
          L.aria.pressed <-- target.map(_.contains(row).toString),
          L.span(
            s"${row.purchase.quantity.withCommas} bought ",
            L.span(L.cls(Card.Styles.label), ShopText.splitChoice(row.purchase, quote, ctx.refresh))
          ),
          PriceElement(quote.total, ctx.cache),
          L.onClick.mapTo(Some(row.index)) --> chosen.writer
        )
      }
    )

  /** The stock when the player gets to the shop. It's only worth asking where they change world, as
    * the stock is always full otherwise. */
  private def arrival(line: ShopLine, entry: Entry, draft: Signal[PurchaseDraft], refresh: ShopRefresh): Option[L.Div] =
    line.stock.filter(_ > 1 && refresh == ShopRefresh.World).map { stock =>
      L.div(
        L.cls(Styles.arrival),
        L.label(L.cls(Card.Styles.label), L.forId(arrivalID), "Stock when you arrive:"),
        numberBox(
          entry.arrivalText.signal,
          Observer { text =>
            entry.arrivalText.set(text)
            count(text).foreach(n => entry.arrivalStock.set(Option.when(n < stock)(n)))
          },
          L.idAttr(arrivalID),
          L.cls(Styles.small)
        ),
        L.span(
          L.cls(Card.Styles.label),
          L.text <-- draft.map(draft =>
            if (draft.arrivalStock.isEmpty) "(full)" else s"of ${stock.withCommas}, in every world"
          )
        )
      )
    }

  private def amount(entry: Entry, target: Signal[Option[Bought]], bundle: Int): L.Div =
    L.div(
      L.cls(Card.Styles.form),
      L.label(
        L.cls(Card.Styles.label),
        L.forId(amountID),
        L.text <-- target.map(target => if (target.isEmpty) "Amount" else "Buy more")
      ),
      L.span(
        L.cls(Card.Styles.controls),
        numberBox(entry.amountText.signal, entry.amountText.writer, L.idAttr(amountID)),
        L.span(
          L.cls(Card.Styles.segments),
          quickAmounts.map(_.toLong * bundle).filter(_ <= Int.MaxValue).map(n =>
            L.button(
              L.cls(Card.Styles.segment),
              L.tpe("button"),
              n.toInt.withCommas,
              L.aria.pressed <-- entry.amountText.signal.map(count(_).contains(n.toInt).toString),
              L.onClick.mapTo(n.toString) --> entry.amountText.writer
            )
          )
        )
      )
    )

  /** What the amount comes to, and anything that stops it from being bought or carried */
  private def amountNotes(draft: PurchaseDraft, player: Player, text: String, entry: Entry, ctx: ShopContext): List[L.HtmlElement] = {
    def instead(n: Int): L.Button =
      L.button(
        L.cls(Card.Styles.link),
        L.tpe("button"),
        s"Buy ${n.withCommas} instead",
        L.onClick.mapTo(n.toString) --> entry.amountText.writer
      )

    val total = draft.existing.map(existing =>
      L.p(
        L.cls(Card.Styles.note, Styles.plain),
        s"${draft.total.withCommas} in total, with the ${existing.quantity.withCommas} already in this step."
      )
    )
    val problem =
      if (text.trim.nonEmpty && count(text).isEmpty)
        Some(L.p(L.cls(Card.Styles.warning, Styles.plain), "Type an amount from 1, such as 250 or 1.5k."))
      else if (draft.amount != draft.wholeAmount)
        Some(L.p(
          L.cls(Card.Styles.warning, Styles.plain),
          s"Only sold in lots of ${draft.bundle.withCommas}. ",
          instead(draft.wholeAmount)
        ))
      else
        draft.room(player, ctx.purchases, ctx.item).map(room =>
          L.p(
            L.cls(Card.Styles.warning, Styles.plain),
            ShopText.noRoom(draft.amount, room),
            Option.when(room > 0)(L.span(" ", instead(room)))
          )
        )
    total.toList ++ problem
  }

  /** The cost, with a table of the ways to split the purchase up where there's a choice */
  private def price(
    line: ShopLine,
    entry: Entry,
    draft: Signal[PurchaseDraft],
    payer: Signal[Player],
    ctx: ShopContext
  ): L.Div = {
    val explained = Var(false)
    L.div(
      L.cls(Styles.price),
      L.child <-- draft.map(tableShape).distinct.map(shape =>
        if (shape.isTable) table(shape, line, entry, draft, ctx)
        else L.div(L.children <-- draft.map(plainCost(_, ctx)))
      ),
      L.div(
        L.cls(Styles.priceFoot),
        L.children <-- Signal.combine(draft, payer).map((draft, player) =>
          ctx.purchases.shortfall(player, draft.effect) match {
            case short if short.isEmpty => List.empty
            case short =>
              val total = short.map((item, amount) => (ShopCurrency.OfItem(item): ShopCurrency) -> amount)
              val amounts = ShopText.inOrder(total).map((currency, n) => ShopText.price(currency, n, ctx.cache))
              List(L.p(L.cls(Card.Styles.warning, Styles.plain), s"You're ${ShopText.list(amounts)} short."))
          }
        ),
        L.button(
          L.cls(Card.Styles.link, Styles.explain),
          L.tpe("button"),
          L.aria.expanded <-- explained.signal,
          L.text <-- explained.signal.map(open => s"How is this worked out? ${if (open) "▴" else "▾"}"),
          L.onClick --> (_ => explained.update(!_))
        ),
        L.children <-- Signal.combine(explained.signal, draft.map(_.arrivalStock).distinct).map {
          case (false, _) => List.empty
          case (true, arrivalStock) =>
            PurchaseExplanation(line, arrivalStock, ctx.refresh, ctx.cache)
              .map(sentence => L.p(L.cls(Card.Styles.note, Styles.plain), sentence))
        }
      )
    )
  }

  /** @param hasChoice whether there's more than one way to split the purchase up
    * @param takesOwn whether the player can type an amount of their own
    */
  private final case class TableShape(isTable: Boolean, hasChoice: Boolean, takesOwn: Boolean)

  private def tableShape(draft: PurchaseDraft): TableShape = {
    val hasChoice = draft.takesOwnSplit || draft.splits.sizeIs > 1
    TableShape(draft.splits.nonEmpty && (hasChoice || draft.quote.times > 1), hasChoice, draft.takesOwnSplit)
  }

  private def table(shape: TableShape, line: ShopLine, entry: Entry, draft: Signal[PurchaseDraft], ctx: ShopContext): L.Div = {
    val isOwn = Signal.combine(entry.ownText.signal, draft).map((text, draft) =>
      shape.takesOwn && (text.trim.nonEmpty || !draft.splits.exists(split => draft.each.contains(split.perRefresh)))
    ).distinct
    val ownQuote = Signal.combine(isOwn, draft).map((isOwn, draft) => Option.when(isOwn)(draft.quote))

    L.div(
      L.div(
        L.cls(Styles.split, Styles.headings),
        L.span(ShopText.eachHeading(ctx.refresh)),
        L.span(ShopText.timesHeading(ctx.refresh)),
        L.span(L.text <-- draft.map(draft => if (draft.existing.isEmpty) "Cost" else "Total cost"))
      ),
      L.children <-- draft.map(_.splits).split(_.perRefresh)((each, _, split) =>
        if (!shape.hasChoice)
          L.div(L.cls(Styles.split), L.span(each.withCommas), splitCells(split.map(split => Some(split.quote)), line, ctx))
        else
          L.button(
            L.cls(Styles.split, Styles.choice),
            L.tpe("button"),
            L.aria.pressed <-- Signal.combine(isOwn, draft).map((isOwn, draft) => (!isOwn && draft.each.contains(each)).toString),
            L.span(if (ctx.refresh == ShopRefresh.Click) s"Up to ${each.withCommas}" else each.withCommas),
            splitCells(split.map(split => Some(split.quote)), line, ctx),
            L.onClick.compose(_.sample(draft)) --> { draft =>
              entry.ownText.set("")
              entry.perRefresh.set(draft.buyingEach(each).perRefresh)
            }
          )
      ),
      Option.when(shape.takesOwn)(
        L.label(
          L.cls(Styles.split, Styles.own),
          L.cls(Styles.chosen) <-- isOwn,
          L.span(
            numberBox(
              Signal.combine(entry.ownText.signal, isOwn, draft).map((text, isOwn, draft) =>
                if (text.nonEmpty || !isOwn) text else draft.each.fold("")(_.toString)
              ),
              entry.ownText.writer,
              L.cls(Styles.small),
              L.placeholder("Other"),
              L.aria.label(s"Another amount ${ShopText.eachTime(ctx.refresh)}"),
              entry.ownText.signal.changes.withCurrentValueOf(draft) --> { (text, draft) =>
                count(text).foreach(n => entry.perRefresh.set(draft.buyingEach(n).perRefresh))
              },
              // Clearing it goes back to buying as many as possible
              L.onInput.mapToValue.filter(_.trim.isEmpty).mapTo(None) --> entry.perRefresh.writer,
              // Shows what's bought, which can be less than what was typed
              L.onBlur.compose(_.sample(isOwn, draft)) --> ((isOwn, draft) =>
                if (isOwn) entry.ownText.set(draft.each.fold("")(_.toString))
              )
            )
          ),
          splitCells(ownQuote, line, ctx)
        )
      ),
      // The rest of a price in several items doesn't depend on the split
      L.children <-- draft.map(draft =>
        ShopText.inOrder(extras(draft.quote.total, line)) match {
          case Nil => List.empty
          case extras => L.div(L.cls(Styles.costHeading), "Plus, in total") :: extras.map(costLine(_, _, ctx))
        }
      )
    )
  }

  private def splitCells(quote: Signal[Option[ShopPricing.Quote]], line: ShopLine, ctx: ShopContext): L.Modifier[L.HtmlElement] =
    List(
      L.span(
        L.children <-- quote.map(_.toList.flatMap(quote =>
          L.span(quote.times.withCommas) ::
            ShopText.uneven(quote, ctx.refresh).map(note => L.span(L.cls(Styles.uneven), s" ($note)")).toList
        ))
      ),
      L.span(
        L.child.maybe <-- quote.map(_.map(quote => PriceElement(quote.total -- extras(quote.total, line).keySet, ctx.cache)))
      )
    )

  private def extras(total: ShopPricing.Total, line: ShopLine): ShopPricing.Total =
    PurchaseSplits.mainCurrency(line).fold(total)(total - _)

  private def costLine(currency: ShopCurrency, amount: Long, ctx: ShopContext): L.Div =
    L.div(
      L.cls(Styles.cost),
      L.span(
        currency match {
          case ShopCurrency.OfItem(item) => ctx.item(item).fullName
          case _: ShopCurrency.Points => ShopText.points(currency).capitalize
        }
      ),
      PriceElement.amount(currency, amount, ctx.cache)
    )

  /** The cost where there's nothing to choose. A price in several items has a line for each. */
  private def plainCost(draft: PurchaseDraft, ctx: ShopContext): List[L.Div] = {
    val heading = if (draft.existing.isEmpty) "Cost" else "Total cost"
    val total = draft.quote.total
    if (total.sizeIs <= 1) List(L.div(L.cls(Styles.cost), L.span(heading), PriceElement(total, ctx.cache)))
    else L.div(L.cls(Styles.costHeading), heading) :: ShopText.inOrder(total).map(costLine(_, _, ctx))
  }

  private def buyButton(
    entry: Entry,
    draft: Signal[PurchaseDraft],
    target: Signal[Option[Bought]],
    table: Shop,
    ctx: ShopContext,
    close: () => Unit
  ): L.Span = {
    val canBuy = Signal.combine(entry.amountText.signal, draft).map((text, draft) =>
      count(text).nonEmpty && draft.amount == draft.wholeAmount
    )
    Card.withTooltip(
      L.button(
        L.cls(Card.Styles.button),
        L.tpe("button"),
        L.text <-- draft.map(draft => s"Buy ${draft.amount.withCommas}${if (draft.existing.isEmpty) "" else " more"}"),
        L.disabled <-- Signal.combine(ctx.buying.add, canBuy).map((add, canBuy) => add.isEmpty || !canBuy),
        L.onClick.compose(_.sample(ctx.buying.add, draft, target)) --> {
          case (Some(add), draft, target) =>
            add(draft, target, table)
            close()
          case _ => ()
        }
      ),
      ItemCardParts.noFocusTip(ctx.buying.add),
      ctx.tooltip
    )
  }

  private def otherSellers(line: ShopLine, entry: Entry, ctx: ShopContext, close: () => Unit): L.HtmlElement =
    ctx.catalogue.shopsSelling(line.item) match {
      case shops if shops > 1 =>
        L.button(
          L.cls(Card.Styles.link),
          L.tpe("button"),
          s"Compare all ${shops.withCommas} shops",
          L.onClick.compose(_.sample(entry.amount)) --> { amount =>
            close()
            ctx.navigation.openSellers(line.item, amount)
          }
        )
      case _ => L.span(L.cls(Card.Styles.note), "Only sold here")
    }

  @js.native @JSImport("/styles/planning/player/shop/purchaseCard.module.css", JSImport.Default)
  private object Styles extends js.Object {
    val source: String = js.native
    val plain: String = js.native
    val small: String = js.native
    val arrival: String = js.native
    val rowChoice: String = js.native
    val row: String = js.native
    val price: String = js.native
    val priceFoot: String = js.native
    val explain: String = js.native
    val split: String = js.native
    val headings: String = js.native
    val choice: String = js.native
    val own: String = js.native
    val chosen: String = js.native
    val uneven: String = js.native
    val cost: String = js.native
    val costHeading: String = js.native
    val foot: String = js.native
  }
}
