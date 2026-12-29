package com.leagueplans.ui.dom.planning.player.shop

import com.raquo.airstream.state.Var
import com.raquo.laminar.api.{L, eventPropToProcessor, textToTextNode}

/** A "?" that shows or hides an explanation. It's lit while the explanation is open. */
object ExplainButton {
  import ShopStyles.Styles

  def apply(question: String, open: Var[Boolean]): L.Button =
    L.button(
      L.cls(Styles.explain),
      L.tpe("button"),
      "?",
      L.aria.label(question),
      L.title(question),
      L.aria.expanded <-- open.signal,
      L.onClick --> (_ => open.update(!_))
    )
}
