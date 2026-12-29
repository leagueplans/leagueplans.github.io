package com.leagueplans.ui.dom.planning.player.shop

import com.leagueplans.uicommon.dom.Tooltip
import com.leagueplans.uicommon.facades.floatingui.Placement
import com.leagueplans.uicommon.wrappers.floatingui.FloatingConfig
import com.raquo.airstream.state.Var
import com.raquo.laminar.api.{L, eventPropToProcessor, textToTextNode}

import scala.scalajs.js
import scala.scalajs.js.annotation.JSImport

/** A "?" that shows or hides an explanation. It's lit while the explanation is open. */
object ExplainButton {
  def apply(question: String, open: Var[Boolean], tooltip: Tooltip): L.Button =
    L.button(
      L.cls(Styles.explain),
      L.tpe("button"),
      "?",
      L.aria.label(question),
      L.aria.expanded <-- open.signal,
      L.onClick --> (_ => open.update(!_)),
      tooltip.register(L.span(question), FloatingConfig.basicTooltip(Placement.top), suppressed = open.signal)
    )

  @js.native @JSImport("/styles/planning/player/shop/explainButton.module.css", JSImport.Default)
  private object Styles extends js.Object {
    val explain: String = js.native
  }
}
