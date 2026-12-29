package com.leagueplans.ui.dom.planning.player.shop

import com.leagueplans.common.model.{ShopCurrency, ShopPricing}
import com.leagueplans.ui.model.player.Cache
import com.leagueplans.uicommon.utils.scala.IntOps.withCommas
import com.raquo.laminar.api.{L, seqToModifier, textToTextNode}

/** A price: each amount, then the picture of that much of the currency. Points have no picture, so
  * they keep their name. Give whatever it's in a tooltip or name that says it in words. */
object PriceElement {
  import ShopStyles.Styles

  private val mostExtras = 2

  def apply(total: ShopPricing.Total, cache: Cache): L.Span =
    ShopText.inOrder(total) match {
      case Nil => L.span("Free")
      case main :: extras if extras.sizeIs > mostExtras =>
        L.span(L.cls(Styles.price), amount(main._1, main._2, cache), s" + ${extras.size} other items")
      case main :: extras =>
        L.span(
          L.cls(Styles.price),
          amount(main._1, main._2, cache),
          extras.map((currency, n) => List[L.Modifier[L.HtmlElement]](" + ", amount(currency, n, cache)))
        )
    }

  def amount(currency: ShopCurrency, n: Long, cache: Cache): L.Span =
    L.span(
      L.cls(Styles.priceAmount),
      n.withCommas,
      currency match {
        case ShopCurrency.OfItem(item) => ItemPicture.inline(cache.items(item), n)
        case _ => L.span(ShopText.points(currency))
      }
    )
}
