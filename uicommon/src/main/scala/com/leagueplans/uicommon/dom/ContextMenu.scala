package com.leagueplans.uicommon.dom

import com.leagueplans.uicommon.dom.ContextMenu.Status
import com.leagueplans.uicommon.utils.laminar.EventProcessorOps.handledWith
import com.leagueplans.uicommon.utils.laminar.EventPropOps.ifUnhandled
import com.leagueplans.uicommon.wrappers.floatingui.{Floating, FloatingConfig}
import com.raquo.airstream.core.{EventStream, Observer, Signal}
import com.raquo.airstream.state.Var
import com.raquo.laminar.api.{L, enrichSource, eventPropToProcessor, seqToModifier}
import com.raquo.laminar.modifiers.Binder
import org.scalajs.dom.{Element, FocusOptions, HTMLElement, KeyValue, MouseEvent, document, window}

import scala.scalajs.js
import scala.scalajs.js.annotation.JSImport

object ContextMenu {
  def apply(): (L.Div, ContextMenu) = {
    val status = Var[Status](Status.Closed)
    val controller = new ContextMenu(status.writer)
    val container =
      L.div(
        L.cls(Styles.container),
        L.child.maybe <-- status.signal.map {
          case open: Status.Open => Some(open.contents)
          case Status.Closed => None
        }
      )

    (container, controller)
  }

  private enum Status {
    case Open(contents: L.HtmlElement)
    case Closed
  }

  @js.native @JSImport("/styles/common/contextMenu.module.css", JSImport.Default)
  private object Styles extends js.Object {
    val container: String = js.native
    val menu: String = js.native
  }
}

final class ContextMenu private[ContextMenu](status: Observer[Status]) {
  def register(
    makeContents: () => L.HtmlElement,
    config: FloatingConfig = FloatingConfig.basicContextMenu()
  ): Binder.Base =
    L.onContextMenu
      .handledWith(_.map(event =>
        Status.Open(createMenu(makeContents, config, event))
      )) --> status

  def registerConditionally(
    makeContents: Signal[Option[() => L.HtmlElement]]
  )(config: FloatingConfig = FloatingConfig.basicContextMenu()): Binder.Base =
    L.onContextMenu
      .ifUnhandled
      .compose(events =>
        events.withCurrentValueOf(makeContents).collect {
          case (event, Some(makeContents)) =>
            event.preventDefault()
            Status.Open(createMenu(makeContents, config, event))
        }
      ) --> status

  def close(): Unit =
    status.onNext(Status.Closed)

  /** Opens a menu at a point on the page, such as below a button that shows more actions. Its first
    * action takes the focus, so that it can be worked from the keyboard, and the focus goes back to
    * where it was once the menu closes, if that's still on the page.
    *
    * Opening is deferred so that, when called from a click handler, the menu's listener for
    * clicks outside it doesn't see the click that opened it. */
  def openAt(
    makeContents: () => L.HtmlElement,
    pageX: Double,
    pageY: Double,
    config: FloatingConfig = FloatingConfig.basicContextMenu()
  ): Unit =
    js.timers.setTimeout(0)(
      status.onNext(Status.Open(createMenu(makeContents, config, pageX, pageY).amend(takesFocus)))
    ): Unit

  private def createMenu(
    makeContents: () => L.HtmlElement,
    config: FloatingConfig,
    event: MouseEvent
  ): L.HtmlElement =
    createMenu(makeContents, config, event.pageX, event.pageY)

  private def createMenu(
    makeContents: () => L.HtmlElement,
    config: FloatingConfig,
    pageX: Double,
    pageY: Double
  ): L.HtmlElement =
    makeContents().amend(
      L.cls(ContextMenu.Styles.menu),
      Floating.anchorTo(pageX, pageY, config),
      closeOnClickOutside,
      closeOnEscape,
      closeOnceOutOfPlace,
      ignoreHeldEnter,
      closeIfAnotherMenuIsOpened
    )

  private val closeOnClickOutside: L.Modifier[L.Element] =
    L.inContext(node =>
      L.documentEvents(
        _.onClick.collect(Function.unlift(event =>
          event.target match {
            case target: Element => Option.when(!node.ref.contains(target))(Status.Closed)
            case _ => Some(Status.Closed)
          }
        ))
      ) --> status
    )

  // Caught on its way down, so that Escape does nothing else while a menu's open, such as clearing
  // the selected row
  private val closeOnEscape: Binder.Base =
    L.documentEvents(
      _.onKeyDown.useCapture.filter(_.key == KeyValue.Escape).preventDefault.stopPropagation.mapToStrict(Status.Closed)
    ) --> status

  // A menu stays at the point where it was opened, so once the page moves under it, it would sit
  // beside something other than what it acts on
  private def closeOnceOutOfPlace: L.Modifier[L.HtmlElement] = {
    // A browser reports a scroll at the start of its next frame. So the first frame can still report
    // one from before the menu opened, such as when the menu key brings the focused row into view.
    var isPastFirstFrame = false
    L.inContext(node =>
      List(
        L.onMountCallback(_ => window.requestAnimationFrame(_ => isPastFirstFrame = true): Unit),
        L.documentEvents(_.onScroll.useCapture)
          .filter(event =>
            isPastFirstFrame && (event.target match {
              case target: Element => !node.ref.contains(target)
              case _ => true
            })
          )
          .mapToStrict(Status.Closed) --> status,
        L.windowEvents(_.onResize).mapToStrict(Status.Closed) --> status
      )
    )
  }

  // Holding Enter on the button that opens a menu would otherwise go on to pick its first action
  private val ignoreHeldEnter: Binder.Base =
    L.onKeyDown.useCapture
      .filter(event => event.repeat && event.key == KeyValue.Enter)
      .preventDefault.stopPropagation --> Observer.empty

  private def takesFocus: L.Modifier[L.HtmlElement] = {
    var previous = Option.empty[HTMLElement]
    L.onMountUnmountCallback[L.HtmlElement](
      mount = ctx => {
        previous = document.activeElement match {
          case element: HTMLElement => Some(element)
          case _ => None
        }
        ctx.thisNode.ref.querySelector("button") match {
          case button: HTMLElement => button.focus(new FocusOptions { preventScroll = true })
          case _ => ()
        }
      },
      // If the focus has gone somewhere else, the user has moved it
      unmount = menu =>
        if (document.activeElement == document.body || menu.ref.contains(document.activeElement))
          previous.foreach(_.focus(new FocusOptions { preventScroll = true }))
    )
  }

  private val closeIfAnotherMenuIsOpened: Binder.Base =
    L.documentEvents(
      _.onContextMenu.ifUnhandled.mapToStrict(Status.Closed)
    ) --> status
}
