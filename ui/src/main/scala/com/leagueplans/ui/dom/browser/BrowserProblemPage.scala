package com.leagueplans.ui.dom.browser

import com.leagueplans.ui.dom.browser.BrowserCheck.Problem
import com.leagueplans.uicommon.dom.Button
import com.leagueplans.uicommon.utils.laminar.EventProcessorOps.handled
import com.raquo.laminar.api.{L, seqToModifier, textToTextNode}

import scala.scalajs.js
import scala.scalajs.js.annotation.JSImport

/** Shown instead of the planner when it won't work well in this browser. Nothing else has been
  * started, so this can't rely on anything that the browser might lack. */
object BrowserProblemPage {
  /** @param onContinue called when the user asks to use the planner anyway, where it can run */
  def apply(problem: Problem, onContinue: () => Unit): L.Div =
    L.div(
      L.cls(Styles.page),
      L.mainTag(
        L.cls(Styles.content),
        problem match {
          case Problem.Unsupported =>
            List(
              title("This browser can't run the planner"),
              text("It's missing something that the planner needs to save your plans. Open leagueplans.com in an up-to-date browser on a desktop or laptop.")
            )
          case Problem.Phone =>
            List(
              title("The planner is made for desktops and laptops"),
              text("It needs a wide screen and a mouse, so it's hard to use on a phone. We recommend opening leagueplans.com on a computer instead."),
              Button(_.handled --> (_ => onContinue())).amend(L.cls(Styles.continue), "Continue anyway")
            )
        }
      )
    )

  private def title(text: String): L.HtmlElement =
    L.h1(L.cls(Styles.title), text)

  private def text(text: String): L.HtmlElement =
    L.p(L.cls(Styles.text), text)

  @js.native @JSImport("/styles/browser/browserProblemPage.module.css", JSImport.Default)
  private object Styles extends js.Object {
    val page: String = js.native
    val content: String = js.native
    val title: String = js.native
    val text: String = js.native
    val continue: String = js.native
  }
}
