package com.leagueplans.ui.dom.planning.details

import com.leagueplans.common.model.{Item, ShopCurrency, ShopRefresh}
import com.leagueplans.ui.dom.planning.player.shop.{ExplainButton, PriceElement, PurchaseExplanation, ShopText}
import com.leagueplans.ui.model.plan.Effect.BuyFromShop
import com.leagueplans.ui.model.plan.{Effect, ItemQuantity}
import com.leagueplans.ui.model.player.Cache
import com.leagueplans.ui.model.player.shop.{PurchaseDraft, Purchases}
import com.leagueplans.uicommon.dom.{Button, ContextMenu, ContextMenuList, InlineEdit, Tooltip}
import com.leagueplans.uicommon.facades.floatingui.Placement
import com.leagueplans.uicommon.facades.fontawesome.freesolid.FreeSolid
import com.leagueplans.uicommon.utils.laminar.EventProcessorOps.{handled, handledWith}
import com.leagueplans.uicommon.utils.laminar.FontAwesome
import com.leagueplans.uicommon.utils.scala.IntOps.withCommas
import com.leagueplans.uicommon.wrappers.floatingui.FloatingConfig
import com.raquo.airstream.core.{Observer, Signal}
import com.raquo.airstream.state.Var
import com.raquo.laminar.api.{L, StringSeqValueMapper, seqToModifier, textToTextNode}
import org.scalajs.dom.{Element, Event, window}

import scala.scalajs.js
import scala.scalajs.js.annotation.JSImport

/** The detail of a purchase: the shop, and what the player is taken to do there, such as "5 a world,
  * 3 worlds, the last 2". How many they buy each time can be clicked to change it. */
object PurchaseDetail {
  private val notCounted = "Points aren't taken off anything."

  /** What the detail says, as text */
  def text(buy: BuyFromShop, purchases: Purchases): String =
    (seller(buy, purchases) :: draftOf(buy, purchases).toList.flatMap(draft =>
      split(draft) :: arrival(draft).map(stock => s"${stock.withCommas} in stock on arrival").toList ++ Option.when(costsPoints(draft))(notCounted)
    )).mkString(" · ")

  /** The detail is drawn again only for another item or shop, or in another game mode. Saving one of its
    * numbers leaves the rest in place, so that a click on another lands. */
  def editable(
    buy: BuyFromShop,
    purchases: Purchases,
    cache: Cache,
    contextMenu: ContextMenu,
    tooltip: Tooltip
  ): RowContent.EditableDetail[Effect] =
    RowContent.EditableDetail(
      key = ("purchase", buy.shop, buy.item, purchases),
      around = ("", ""),
      draw = (effect, _, onChange, onStatus) =>
        PurchaseDetail(buy, effect, purchases, cache, contextMenu, tooltip, onChange, onStatus)
    )

  /** @param first the purchase as the detail is drawn, whose shop and item stay the same
    * @param effect the purchase as it changes
    */
  private def apply(
    first: BuyFromShop,
    effect: Signal[Effect],
    purchases: Purchases,
    cache: Cache,
    contextMenu: ContextMenu,
    tooltip: Tooltip,
    onChange: Observer[Effect],
    onStatus: Observer[Option[Either[String, Effect]]]
  ): L.Div = {
    val explained = Var(false)
    L.div(
      L.div(seller(first, purchases)),
      draftOf(first, purchases).toList.flatMap { firstDraft =>
        def toDraft(effect: Effect): PurchaseDraft =
          effect match {
            case buy: BuyFromShop => draftOf(buy, purchases).getOrElse(firstDraft)
            case _ => firstDraft
          }
        val draft = effect.map(toDraft)

        List[L.Modifier[L.Div]](
          L.div(
            L.cls(Styles.split),
            L.child <-- draft.map(SplitControl.of).distinct.map(
              splitElement(_, effect, toDraft, cache.items(first.item), purchases, contextMenu, onChange, onStatus)
            ),
            ExplainButton("How is this worked out?", explained, tooltip)
          ),
          L.child.maybe <-- draft.map(arrival(_).isDefined).distinct.map(Option.when(_)(
            L.div(
              edit(effect, e => arrival(toDraft(e)), "Stock when you arrive", withArrival(purchases), onChange, onStatus),
              s" in stock when you arrive, of ${firstDraft.line.stock.fold("")(_.withCommas)}"
            )
          )),
          L.child.maybe <-- draft.map(costsPoints).distinct.map(Option.when(_)(L.div(notCounted))),
          L.div(
            L.cls(Styles.explanation),
            L.display <-- explained.signal.map(if (_) "" else "none"),
            L.children <-- draft.map(_.arrivalStock).distinct.map(arrivalStock =>
              PurchaseExplanation(firstDraft.line, arrivalStock, firstDraft.refresh, cache).map(L.p(_))
            )
          )
        )
      }
    )
  }

  /** What a purchase costs, to follow how many are bought, or None if the shop doesn't sell the item */
  def price(buy: BuyFromShop, purchases: Purchases, cache: Cache, tooltip: Tooltip): Option[L.Span] =
    purchases.quote(buy).map(quote =>
      L.span(
        L.cls(Styles.price),
        "for ",
        PriceElement(quote.total, cache),
        tooltip.register(L.span(ShopText.total(quote.total, cache)), FloatingConfig.basicTooltip(Placement.top))
      )
    )

  /** Changes how many are bought each time the shop is full */
  def withEach(purchases: Purchases)(effect: Effect, text: String): Either[String, Effect] =
    changed(purchases, effect, text)(_.buyingEach(_))

  /** Changes how many the shop has when the player gets there */
  def withArrival(purchases: Purchases)(effect: Effect, text: String): Either[String, Effect] =
    changed(purchases, effect, text)(_.arrivingAt(_))

  private def changed(purchases: Purchases, effect: Effect, text: String)(
    change: (PurchaseDraft, Int) => PurchaseDraft
  ): Either[String, Effect] =
    (effect, ItemQuantity.parse(text)) match {
      case (buy: BuyFromShop, Right(ItemQuantity.Exact(n))) =>
        draftOf(buy, purchases).map(change(_, n).effect).toRight("The shop doesn't sell this")
      case _ => Left("Type an amount from 1, such as 5")
    }

  private def draftOf(buy: BuyFromShop, purchases: Purchases): Option[PurchaseDraft] =
    purchases.terms(buy.shop, buy.item).toOption.map(line =>
      PurchaseDraft(buy.shop, line, purchases.refresh, buy.quantity, buy.perRefresh, buy.arrivalStock, existing = None)
    )

  private def seller(buy: BuyFromShop, purchases: Purchases): String =
    purchases.shops.get(buy.shop).fold("A shop that's no longer in the game")(shop =>
      shop.name + shop.label.fold("")(_ => s" · ${ShopText.tableLabel(shop)}")
    )

  private def split(draft: PurchaseDraft): String =
    draft.each match {
      case None => "The price never changes"
      case Some(_) if draft.refresh == ShopRefresh.Click => ShopText.clicks(draft.quote)
      case Some(each) => s"${each.withCommas} ${ShopText.afterEach(draft.quote, draft.refresh)}"
    }

  /** The stock on arrival, if the shop isn't full then */
  private def arrival(draft: PurchaseDraft): Option[Int] =
    draft.arrivalStock.filter(stock => draft.refresh == ShopRefresh.World && draft.line.stock.exists(stock < _))

  private def costsPoints(draft: PurchaseDraft): Boolean =
    draft.quote.total.keys.exists {
      case _: ShopCurrency.Points => true
      case _: ShopCurrency.OfItem => false
    }

  /** How the player changes how many they buy each time */
  private enum SplitControl {
    case Typed
    /** A click buys what one of the game's buttons does, so there's a menu of those */
    case Menu
    case Fixed
  }

  private object SplitControl {
    def of(draft: PurchaseDraft): SplitControl =
      if (draft.each.isEmpty) Fixed
      else if (draft.takesOwnSplit) Typed
      else if (draft.refresh == ShopRefresh.Click && draft.splits.sizeIs > 1) Menu
      else Fixed
  }

  private def splitElement(
    control: SplitControl,
    effect: Signal[Effect],
    toDraft: Effect => PurchaseDraft,
    item: Item,
    purchases: Purchases,
    contextMenu: ContextMenu,
    onChange: Observer[Effect],
    onStatus: Observer[Option[Either[String, Effect]]]
  ): L.Span = {
    val draft = effect.map(toDraft)
    control match {
      case SplitControl.Typed =>
        L.span(
          edit(effect, toDraft(_).each, s"${item.fullName} ${ShopText.eachTime(purchases.refresh)}", withEach(purchases), onChange, onStatus),
          L.text <-- draft.map(draft => s" ${ShopText.afterEach(draft.quote, draft.refresh)}")
        )
      case SplitControl.Menu =>
        val around = draft.map(aroundChoice)
        L.span(
          L.text <-- around.map(_.before),
          clickChoice(draft, contextMenu, onChange),
          L.text <-- around.map(_.after)
        )
      case SplitControl.Fixed =>
        L.span(L.text <-- draft.map(split))
    }
  }

  private def aroundChoice(draft: PurchaseDraft): (before: String, after: String) =
    // Every click buys the same, so the choice stands in for the amount
    if (draft.quote.batches.map(_.quantity) == draft.each.toList)
      (before = s"In ${ShopText.count(draft.quote.times, "click")} of ", after = "")
    else
      (before = s"${split(draft)}, up to ", after = " a click")

  private def clickChoice(draft: Signal[PurchaseDraft], contextMenu: ContextMenu, onChange: Observer[Effect]): L.Button = {
    def menu(draft: PurchaseDraft): L.HtmlElement =
      ContextMenuList.from(
        draft.splits.map { split =>
          val isChosen = draft.each.contains(split.perRefresh)
          val button = Button(_.handled --> { _ =>
            if (!isChosen) onChange.onNext(draft.buyingEach(split.perRefresh).effect)
            contextMenu.close()
          })
          val icon = if (isChosen) FontAwesome.icon(FreeSolid.faCheck) else L.span()
          ContextMenuList.Item(icon, s"Up to ${split.perRefresh.withCommas} a click", button)
        }
      )

    val openMenu = Observer[(Event, PurchaseDraft)] { (event, draft) =>
      val rect = event.currentTarget.asInstanceOf[Element].getBoundingClientRect()
      contextMenu.openAt(() => menu(draft), rect.left + window.scrollX, rect.bottom + window.scrollY)
    }
    val each = draft.map(_.each.fold("")(_.withCommas)).distinct
    Button(_.handledWith(_.withCurrentValueOf(draft)) --> openMenu).amend(
      L.cls(Styles.number, Styles.choice),
      L.aria.label <-- each.map(each => s"Up to $each a click. Change how many"),
      L.aria.hasPopup(true),
      L.text <-- each
    )
  }

  /** @param shown the number on the button, which the box starts with */
  private def edit(
    effect: Signal[Effect],
    shown: Effect => Option[Int],
    label: String,
    parse: (Effect, String) => Either[String, Effect],
    onChange: Observer[Effect],
    onStatus: Observer[Option[Either[String, Effect]]]
  ): L.Span =
    InlineEdit[Effect](
      value = effect,
      display = effect.map(shown).distinct.map(n => L.span(L.cls(Styles.number), n.fold("")(_.withCommas))),
      label = Signal.fromValue(label),
      toText = shown(_).fold("")(_.toString),
      parse = parse,
      onCommit = onChange,
      onStatus = onStatus,
      inputMode = "numeric",
      step = (_, text, by) => ItemQuantity.stepped(text, by)
    ).amend(L.cls(Styles.edit))

  @js.native @JSImport("/styles/planning/details/purchaseDetail.module.css", JSImport.Default)
  private object Styles extends js.Object {
    val split: String = js.native
    val edit: String = js.native
    val number: String = js.native
    val choice: String = js.native
    val explanation: String = js.native
    val price: String = js.native
  }
}
