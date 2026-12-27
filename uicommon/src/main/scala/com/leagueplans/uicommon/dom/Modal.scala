package com.leagueplans.uicommon.dom

import com.leagueplans.uicommon.utils.laminar.EventProcessorOps.handledAs
import com.raquo.airstream.core.{Observer, Signal, Sink}
import com.raquo.airstream.state.Var
import com.raquo.laminar.api.{L, enrichSource, eventPropToProcessor, seqToModifier}
import com.raquo.laminar.nodes.ReactiveHtmlElement
import org.scalajs.dom.{HTMLElement, document}
import org.scalajs.dom.html.Dialog

import scala.scalajs.js
import scala.scalajs.js.annotation.JSImport

object Modal {
  def apply(popovers: L.Element): (ReactiveHtmlElement[Dialog], Modal) = {
    val contents = Var(Option.empty[L.Element])
    var pressedOutside = false

    val element =
      L.dialogTag(
        L.cls(Styles.dialog),
        // Screen readers announce the dialog when it opens, not the contents, so it takes their name
        L.aria.labelledBy <-- contents.signal.map(_.flatMap(titleID).getOrElse("")),
        L.div(
          L.cls(Styles.contents),
          L.child.maybe <-- contents,
        ),
        // Ordering is important here. The popovers may steal focus from the modal contents
        // on mounting if they are listed first
        L.child.maybe <-- contents.signal.map(_.map(_ => popovers)),
        L.inContext(node =>
          List(
            contents.signal.map(_.nonEmpty) --> {
              case true =>
                if (!node.ref.open) {
                  node.ref.showModal()
                  // showModal focuses the first focusable element in the dialog. If the modal
                  // contents have none, that'll be in the popovers, such as a toast's dismiss
                  // button. Pressing enter would then dismiss the toast.
                  document.activeElement match {
                    case active: HTMLElement if popovers.ref.contains(active) => active.blur()
                    case _ => ()
                  }
                }
              case false => if (node.ref.open) node.ref.close()
            },
            // Only a press that starts outside the contents closes the dialog. Selecting text by
            // dragging out of a field ends in a click on the dialog as well.
            L.onMouseDown --> (event => pressedOutside = event.target == node.ref),
            L.onClick.filterByTarget(_ == node.ref).filter(_ => pressedOutside).handledAs(None) --> contents
          )
        ),
        L.eventProp("close").mapToStrict(None) --> contents
      )

    (element, new Modal(contents))
  }

  private def titleID(contents: L.Element): Option[String] =
    Option(contents.ref.getAttribute(L.aria.labelledBy.name))

  @js.native @JSImport("/styles/common/modal.module.css", JSImport.Default)
  object Styles extends js.Object {
    val dialog: String = js.native
    val contents: String = js.native

    val form: String = js.native
    val title: String = js.native
    
    val button: String = js.native
  }
}

final class Modal private(contents: Var[Option[L.Element]]) extends Sink[Option[L.Element]] {
  export contents.toObserver

  def show(content: L.Element): Unit =
    contents.set(Some(content))

  def close(): Unit =
    contents.set(None)

  val isOpen: Signal[Boolean] =
    contents.signal.map(_.isDefined).distinct
}
