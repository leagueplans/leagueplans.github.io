package com.leagueplans.uicommon.dom.form

import com.raquo.laminar.api.{L, eventPropToProcessor, seqToModifier}

/** Selects a text box's contents when a click moves into it, as Tab does, so that typing replaces
  * what's there. Further clicks place the caret, and dragging still selects part of the text. */
object SelectOnClick {
  def apply(): L.Modifier[L.Input] =
    L.inContext { node =>
      // Set between the box taking the focus and the click that gave it, if there was one
      var justFocused = false
      List(
        L.onFocus --> (_ => justFocused = true),
        L.onKeyDown --> (_ => justFocused = false),
        L.onClick --> { _ =>
          if (justFocused && node.ref.selectionStart == node.ref.selectionEnd) node.ref.select()
          justFocused = false
        }
      )
    }
}
