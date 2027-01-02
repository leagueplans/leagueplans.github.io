package com.leagueplans.ui.dom.planning.player.item.card

import com.leagueplans.common.model.Item
import com.leagueplans.ui.dom.planning.player.card.Card
import com.leagueplans.ui.dom.planning.player.shop.{ShopNavigation, ShopText}
import com.leagueplans.ui.dom.planning.section.SectionKey
import com.leagueplans.ui.model.player.shop.Purchases
import com.leagueplans.uicommon.dom.Tooltip
import com.raquo.airstream.core.{Observer, Signal}
import com.raquo.laminar.api.{L, eventPropToProcessor, textToTextNode}

/** A button on an item's card that opens the Shops section, comparing the shops that sell the item */
final class ShopsLink(
  purchases: Signal[Purchases],
  navigation: ShopNavigation,
  openSection: Observer[SectionKey],
  tooltip: Tooltip
) {
  /** There's no button for an item that no shop sells in the plan's game mode
    *
    * @param amount how many to compare the shops for, when the button's clicked
    */
  def button(item: Item, amount: () => Int, close: () => Unit): L.Modifier[L.HtmlElement] =
    L.child.maybe <-- purchases.map(_.shopsSelling(item.id)).distinct.map(count =>
      Option.when(count > 0)(Card.withTooltip(
        L.button(
          L.cls(Card.Styles.ghost),
          L.tpe("button"),
          ShopText.count(count, "shop"),
          L.onClick --> { _ =>
            navigation.openSellers(item.id, amount())
            openSection.onNext(SectionKey.Shops)
            close()
          }
        ),
        Signal.fromValue("See where to buy this item, and what it costs"),
        tooltip
      ))
    )
}
