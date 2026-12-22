package com.leagueplans.uicommon.utils.dom

import org.scalajs.dom.KeyboardEvent

/** Languages such as Chinese, Japanese and Korean are typed through an input method, which turns
  * what's typed into words. While it does, it uses keys for itself: Enter accepts a suggestion, Escape
  * drops it, and the arrows move between them. The page hears about those keys too.
  */
object InputMethod {
  /** What browsers give as the key code of a key that the input method is using */
  private val usedKeyCode = 229

  /** Whether the key is for the input method, so the page should leave it alone. Safari ends the
    * composition before it sends the Enter that did so, which only the key code gives away. */
  def isUsing(event: KeyboardEvent): Boolean =
    isUsing(event.isComposing, event.keyCode)

  private[dom] def isUsing(isComposing: Boolean, keyCode: Int): Boolean =
    isComposing || keyCode == usedKeyCode
}
