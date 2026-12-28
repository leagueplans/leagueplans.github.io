package com.leagueplans.uicommon.utils.dom

import org.scalajs.dom.{KeyValue, KeyboardEvent}

/** The arrow keys that step the number in a text box, as a number box does */
object ArrowStep {
  /** How far the key steps the number: 1 for up, -1 for down, and nothing for any other key. With
    * Ctrl, Alt or Cmd held, the arrows are shortcuts for moving around the plan, so someone who
    * presses one while still in the box doesn't mean to change the number. */
  def of(event: KeyboardEvent): Option[Int] =
    if (InputMethod.isUsing(event)) None
    else of(event.key, hasModifier = event.ctrlKey || event.altKey || event.metaKey)

  private[dom] def of(key: String, hasModifier: Boolean): Option[Int] =
    key match {
      case _ if hasModifier => None
      case KeyValue.ArrowUp => Some(1)
      case KeyValue.ArrowDown => Some(-1)
      case _ => None
    }
}
