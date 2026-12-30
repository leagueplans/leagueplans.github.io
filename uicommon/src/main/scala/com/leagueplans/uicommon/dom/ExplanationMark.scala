package com.leagueplans.uicommon.dom

import com.raquo.laminar.api.{L, textToTextNode}

import scala.scalajs.js
import scala.scalajs.js.annotation.JSImport

/** A "?" in a circle, for a button that opens an explanation. It brightens when the button is pointed at,
  * and is lit while the button's `aria-expanded` says that the explanation is open. A notice, which is text
  * already on show, has a filled circle with an "i" instead, and can't be clicked.
  *
  * Screen readers skip it, so the button needs a name that says what it explains.
  */
object ExplanationMark {
  def apply(): L.Span =
    L.span(L.cls(Styles.mark), L.aria.hidden(true), "?")

  @js.native @JSImport("/styles/common/explanationMark.module.css", JSImport.Default)
  private object Styles extends js.Object {
    val mark: String = js.native
  }
}
