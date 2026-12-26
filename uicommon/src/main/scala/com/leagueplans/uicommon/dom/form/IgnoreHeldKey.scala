package com.leagueplans.uicommon.dom.form

import com.raquo.laminar.api.{L, eventPropToProcessor, seqToModifier}

/** Keeps a key that's still held down as a text box takes the focus from being typed into it. Add it
  * to boxes that a keyboard shortcut moves the focus to: holding the shortcut's key for a moment too
  * long would otherwise repeat its letter into the box. */
object IgnoreHeldKey {
  def apply(): L.Modifier[L.HtmlElement] =
    L.inContext { _ =>
      // Whether a key has been pressed since the box took the focus. Until then, a repeat can only
      // come from a key that was already held.
      var pressedHere = false
      List(
        L.onFocus --> (_ => pressedHere = false),
        L.onKeyDown --> (event =>
          if (!event.repeat) pressedHere = true
          else if (!pressedHere) event.preventDefault()
        )
      )
    }
}
