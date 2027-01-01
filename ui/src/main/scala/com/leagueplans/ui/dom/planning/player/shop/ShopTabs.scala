package com.leagueplans.ui.dom.planning.player.shop

import com.leagueplans.uicommon.utils.scala.IntOps.withCommas
import com.raquo.airstream.core.{Observer, Signal}
import com.raquo.laminar.api.{L, eventPropToProcessor, seqToModifier, textToTextNode}
import org.scalajs.dom.{HTMLElement, KeyboardEvent}

import scala.scalajs.js
import scala.scalajs.js.annotation.JSImport

/** The tabs at the top of the front page and of search results: one on its own, then the ways to
  * list shops */
object ShopTabs {
  /** @param count how many things the tab has, if it says. A tab with none can't be opened. It's
    *              still shown, so that the others don't move. */
  final case class Tab[T](value: T, label: String, count: Signal[Option[Int]])

  def apply[T](onPick: Observer[T], selected: Signal[T], first: Tab[T], byShop: List[Tab[T]]): L.Div =
    L.div(
      L.cls(Styles.tabs),
      L.role("tablist"),
      tab(first, onPick, selected, prefix = ""),
      L.span(L.cls(Styles.tabsHeading), L.aria.hidden(true), "Shops by:"),
      byShop.map(tab(_, onPick, selected, prefix = "Shops by ")),
      L.onKeyDown --> moveFocus
    )

  private def tab[T](tab: Tab[T], onPick: Observer[T], selected: Signal[T], prefix: String): L.Button =
    L.button(
      L.cls(Styles.tab),
      L.tpe("button"),
      L.role("tab"),
      L.aria.label <-- tab.count.map(count =>
        s"$prefix${if (prefix.isEmpty) tab.label else tab.label.toLowerCase}${count.fold("")(count => s", $count")}"
      ),
      L.aria.selected <-- selected.map(_ == tab.value),
      L.disabled <-- tab.count.map(_.contains(0)),
      tab.label,
      L.child.maybe <-- tab.count.map(_.filter(_ > 0).map(count => L.span(L.cls(Styles.tabCount), count.withCommas))),
      L.onClick.mapTo(tab.value) --> onPick
    )

  /** The arrow keys go between tabs, as well as Tab */
  private def moveFocus(event: KeyboardEvent): Unit = {
    val step = event.key match {
      case "ArrowRight" => 1
      case "ArrowLeft" => -1
      case _ => 0
    }
    if (step != 0) {
      val tabs = event.currentTarget.asInstanceOf[HTMLElement].querySelectorAll("[role=tab]:not(:disabled)")
      val now = tabs.indexWhere(_ == event.target)
      if (now >= 0) {
        event.preventDefault()
        tabs((now + step + tabs.length) % tabs.length).asInstanceOf[HTMLElement].focus()
      }
    }
  }

  @js.native @JSImport("/styles/planning/player/shop/shopTabs.module.css", JSImport.Default)
  private object Styles extends js.Object {
    val tabs: String = js.native
    val tabsHeading: String = js.native
    val tab: String = js.native
    val tabCount: String = js.native
  }
}
