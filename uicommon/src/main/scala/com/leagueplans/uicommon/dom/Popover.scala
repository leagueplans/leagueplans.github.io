package com.leagueplans.uicommon.dom

import com.leagueplans.uicommon.facades.floatingui.{Boundary, FlipOptions, MiddlewareState, OffsetOptions, Placement, Rect, ShiftOptions}
import com.leagueplans.uicommon.utils.laminar.LaminarOps.onKey
import com.leagueplans.uicommon.wrappers.floatingui.{Floating, FloatingConfig}
import com.raquo.airstream.core.{Observer, Signal}
import com.raquo.airstream.state.Var
import com.raquo.laminar.api.{L, enrichSource, eventPropToProcessor, seqToModifier}
import org.scalajs.dom.{Element, FocusOptions, HTMLElement, KeyValue, document}

import scala.scalajs.js
import scala.scalajs.js.JSConverters.JSRichOption
import scala.scalajs.js.annotation.JSImport

/** A card anchored to an element, such as the card that opens beside an item. One card is open
  * at a time. A card closes when Esc is pressed, when something outside it is clicked, or when
  * its anchor is removed from the page.
  *
  * A card opened from the keyboard takes the focus, as it's at the end of the page, so Tab would
  * otherwise take a long way to reach it. The focus goes back to where it was once the card closes.
  */
object Popover {
  def apply(): (L.Div, Popover) = {
    val status = Var(Option.empty[Open])
    val controller = new Popover(status)

    val container =
      L.div(
        L.cls(Styles.container),
        L.child.maybe <-- status.signal.map(_.map(_.card))
      )

    (container, controller)
  }

  private final case class Open(anchor: Element, card: L.HtmlElement)

  /** The space between a card and its anchor */
  private def gap(below: Boolean): Double =
    if (below) 4 else 8

  /** Whether a card fits on either side of its anchor without leaving the boundary. Everything is
    * measured along the axis that the card opens on.
    *
    * @param size the card's size, with the gap between it and the anchor
    */
  private[dom] def fitsWithin(
    boundary: (start: Double, end: Double),
    anchor: (start: Double, end: Double),
    size: Double
  ): Boolean =
    anchor.end + size <= boundary.end || anchor.start - size >= boundary.start

  @js.native @JSImport("/styles/common/popover.module.css", JSImport.Default)
  private object Styles extends js.Object {
    val container: String = js.native
    val card: String = js.native
  }
}

final class Popover private[Popover](status: Var[Option[Popover.Open]]) {
  /** Opens a card beside the anchor: to its right when there's room within the boundary, and
    * otherwise to its left. Cards for wide anchors, such as the rows of a list, should open below
    * them instead, against their right edge.
    *
    * Opening is deferred so that, when called from a click handler, the card's listener for
    * clicks outside it doesn't see the click that opened it.
    *
    * @param boundary the area the card should prefer to stay within, such as the column the
    *                 anchor sits in, so that the card doesn't cover the rest of the page. It's
    *                 ignored where it has no room for the card on either side of the anchor, so
    *                 that the card isn't pushed off the page instead.
    * @param below whether to open below the anchor rather than beside it
    * @param alignStart whether a card opened below the anchor lines up with the anchor's left
    *                   edge, rather than its right
    * @param immediately opens the card now, rather than deferring, for when it isn't opened by a click
    */
  def open(
    anchor: Element,
    contents: L.HtmlElement,
    boundary: Option[Element] = None,
    below: Boolean = false,
    alignStart: Boolean = false,
    immediately: Boolean = false
  ): Unit = {
    def show(): Unit =
      status.set(Some(Popover.Open(anchor, decorate(anchor, contents, boundary, below, alignStart))))
    if (immediately) show() else js.timers.setTimeout(0)(show()): Unit
  }

  def close(): Unit =
    status.set(None)

  def isAnchoredTo(element: Element): Signal[Boolean] =
    status.signal.map(_.exists(_.anchor == element)).distinct

  /** Whether a card is open on the element now, such as for a click on it to close the card */
  def isOpenOn(element: Element): Boolean =
    status.now().exists(_.anchor == element)

  /** Whether any card is open now */
  def isOpen: Boolean =
    status.now().nonEmpty

  /** Add to anything a card can be anchored to, so that its card closes when it's removed */
  val closesWithAnchor: L.Modifier[L.Element] =
    L.onUnmountCallback(element =>
      if (isOpenOn(element.ref)) close()
    )

  private def decorate(
    anchor: Element,
    contents: L.HtmlElement,
    maybeBoundary: Option[Element],
    below: Boolean,
    alignStart: Boolean
  ): L.HtmlElement = {
    // Worked out each time the card is placed, as it depends on the card's size
    def flipBoundary(card: Rect): js.UndefOr[Boundary] =
      maybeBoundary.filter { element =>
        val area = element.getBoundingClientRect()
        val target = anchor.getBoundingClientRect()
        if (below) Popover.fitsWithin((area.top, area.bottom), (target.top, target.bottom), card.height + Popover.gap(below))
        else Popover.fitsWithin((area.left, area.right), (target.left, target.right), card.width + Popover.gap(below))
      }.orUndefined
    val config =
      FloatingConfig(
        placement = Some(
          if (!below) Placement.rightStart
          else if (alignStart) Placement.bottomStart
          else Placement.bottomEnd
        ),
        offset = Some(new OffsetOptions { mainAxis = Popover.gap(below) }),
        flip = Some((state: MiddlewareState) => new FlipOptions {
          fallbackPlacements = js.Array(
            if (!below) Placement.leftStart
            else if (alignStart) Placement.topStart
            else Placement.topEnd
          )
          boundary = flipBoundary(state.rects.floating)
        }),
        shift = Some(new ShiftOptions { padding = 8 }),
        fadeIn = false
      )

    contents.amend(
      L.cls(Popover.Styles.card),
      Floating.anchorTo(anchor, config),
      closeOnClickOutside(anchor),
      takeFocusFrom(anchor),
      L.documentEvents(_.onKey(KeyValue.Escape)) --> Observer[Any](_ => close())
    )
  }

  private def takeFocusFrom(anchor: Element): L.Modifier[L.HtmlElement] = {
    val opener = document.activeElement match {
      // Browsers only call the focus visible on a button if it got there by keyboard
      case element: HTMLElement if anchor.contains(element) && element.matches(":focus-visible") => Some(element)
      case _ => None
    }

    opener.map(opener =>
      List(
        L.tabIndex(-1),
        L.onMountUnmountCallback[L.HtmlElement](
          // Leaves the focus where it is if something in the card has already taken it
          mount = ctx => js.timers.setTimeout(0)(
            if (!ctx.thisNode.ref.contains(document.activeElement))
              ctx.thisNode.ref.focus(new FocusOptions { preventScroll = true })
          ): Unit,
          // If the focus has gone somewhere else, the user has moved it
          unmount = card =>
            if (document.activeElement == document.body || card.ref.contains(document.activeElement)) opener.focus()
        )
      )
    ).getOrElse(List.empty)
  }

  // Clicks on the anchor are left to the anchor, which may toggle its card
  private def closeOnClickOutside(anchor: Element): L.Modifier[L.Element] =
    L.inContext(node =>
      L.documentEvents(_.onMouseDown) --> Observer[org.scalajs.dom.MouseEvent](event =>
        event.target match {
          case target: Element if node.ref.contains(target) || anchor.contains(target) => ()
          case _ => close()
        }
      )
    )
}
