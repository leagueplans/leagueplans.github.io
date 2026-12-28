package com.leagueplans.uicommon.dom

import com.raquo.laminar.api.{L, enrichSource, eventPropToProcessor, seqToModifier}

import scala.scalajs.js.timers.setTimeout

/** Does something once the focus leaves a box, such as saving what's typed in it.
  *
  * Saving can move what's around the box. Pressing the mouse on something else takes the focus from
  * the box, so if that saved straight away, what was pressed could move before the button was let go,
  * and the click would do nothing. This waits for the click instead, and goes just before whatever
  * was clicked hears about it, so that it works with what's been saved.
  *
  * If the action takes what was clicked off the page, the click still does nothing.
  */
object OnLeave {
  def apply(action: () => Unit): L.Modifier[L.HtmlElement] =
    apply(action, withoutMouse = action)

  /** @param withoutMouse what to do instead when something other than the mouse takes the focus */
  def apply(action: () => Unit, withoutMouse: () => Unit): L.Modifier[L.HtmlElement] = {
    val timing = Timing(action, withoutMouse, soon = later => setTimeout(0)(later()): Unit)
    List(
      // Only the main button clicks
      L.documentEvents(_.onMouseDown.useCapture).filter(_.button == 0) --> (_ => timing.press()),
      L.documentEvents(_.onClick.useCapture) --> (_ => timing.finish()),
      L.documentEvents(_.onMouseUp.useCapture) --> (_ => timing.release()),
      // There's no click after a drag. Acting can replace what's being dragged, so it has to come before
      // anything hears that the drag has started, or that would never hear of its end.
      L.documentEvents(_.onDragStart.useCapture) --> (_ => timing.finish()),
      // A key pressed with the button held down can change what the text would be saved to
      L.documentEvents(_.onKeyDown.useCapture) --> (_ => timing.finish()),
      // The browser can say nothing about the button being let go once it has opened a menu, as
      // Ctrl + click does on a Mac
      L.documentEvents(_.onContextMenu.useCapture) --> (_ => timing.release()),
      L.onBlur --> (_ => timing.leave()),
      L.onUnmountCallback(_ => timing.finish())
    )
  }

  /** Decides when to act, from what the mouse does
    *
    * @param withoutMouse what to do instead when the focus leaves without the mouse
    * @param soon runs something once the browser has finished with the current event, and any that
    *             follow straight on from it, as a click does from letting go of the button
    */
  private[dom] final class Timing(action: () => Unit, withoutMouse: () => Unit, soon: (() => Unit) => Unit) {
    private var isPressed = false
    private var hasLeft = false

    def press(): Unit = {
      finish()
      isPressed = true
    }

    def leave(): Unit =
      if (isPressed) hasLeft = true else withoutMouse()

    /** There's no click if the button is let go over something else */
    def release(): Unit =
      soon(() => finish())

    /** Stops waiting, and acts if the focus has left */
    def finish(): Unit = {
      isPressed = false
      if (hasLeft) {
        hasLeft = false
        action()
      }
    }
  }
}
