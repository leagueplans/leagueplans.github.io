package com.leagueplans.uicommon.dom

import com.leagueplans.uicommon.utils.laminar.EventProcessorOps.handledAs
import com.raquo.laminar.api.{L, seqToModifier, textToTextNode}
import com.raquo.laminar.nodes.ReactiveHtmlElement
import com.raquo.laminar.tags.HtmlTag
import org.scalajs.dom.HTMLElement

import scala.scalajs.js
import scala.scalajs.js.annotation.JSImport

/** The frame shared by the dialogs: a panel, with a title and a close button along the top */
object DialogFrame {
  /** @param tag what the frame is, such as a form
    * @param titleID an ID for the title, which names the dialog
    * @param modal what the close button closes
    * @param content everything under the title. It also gives the frame its width.
    */
  def apply[E <: HTMLElement](tag: HtmlTag[E], titleID: String, title: String, modal: Modal)(
    content: L.Modifier[ReactiveHtmlElement[E]]*
  ): ReactiveHtmlElement[E] =
    tag(
      L.cls(Styles.frame),
      L.aria.labelledBy(titleID),
      L.div(
        L.cls(Styles.titleBar),
        L.h2(L.cls(Styles.title), L.idAttr(titleID), title),
        Button(_.handledAs(()) --> (_ => modal.close())).amend(
          L.cls(Styles.close),
          L.aria.label("Close"),
          StrokedIcon.close()
        )
      ),
      content
    )

  @js.native @JSImport("/styles/common/dialogFrame.module.css", JSImport.Default)
  private object Styles extends js.Object {
    val frame: String = js.native
    val titleBar: String = js.native
    val title: String = js.native
    val close: String = js.native
  }
}
