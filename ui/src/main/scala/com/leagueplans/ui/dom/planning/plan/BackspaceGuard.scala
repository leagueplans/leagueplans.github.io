package com.leagueplans.ui.dom.planning.plan

import com.leagueplans.ui.dom.planning.plan.BackspaceGuard.timeLimit
import org.scalajs.dom.KeyValue

import scala.concurrent.duration.{DurationInt, FiniteDuration}

object BackspaceGuard {
  /** Long enough to notice a slip, and short enough that the player still remembers pressing Enter */
  val timeLimit: FiniteDuration = 3.seconds
}

/** Tells when Backspace was probably meant for a text box that Enter has just closed, to correct a slip.
  * Pressed on the page, it would delete the focused step, or the selected effect. It's ignored until the
  * player clicks, presses any other key, or leaves it alone for the time limit. Each press that's ignored
  * starts the time again, so that correcting several letters can't end in a deletion. Delete always works.
  */
final class BackspaceGuard {
  private var ignoredUntil: Option[FiniteDuration] = None

  /** @param isRepeat whether the key is being held down, which it can be until after the box has closed
    * @param inTextBox whether it was pressed in something that can be typed into
    * @param time when it was pressed, from any fixed point
    */
  def onKeyDown(key: String, isRepeat: Boolean, inTextBox: Boolean, time: FiniteDuration): Unit =
    key match {
      case KeyValue.Enter =>
        if (!isRepeat || inTextBox) ignoredUntil = Option.when(inTextBox)(time + timeLimit)
      case KeyValue.Backspace =>
        ignoredUntil = ignoredUntil.filter(time < _).map(_ => time + timeLimit)
      case _ =>
        ignoredUntil = None
    }

  def onClick(): Unit =
    ignoredUntil = None

  /** Whether to ignore the key that [[onKeyDown]] was last told about */
  def ignores(key: String): Boolean =
    ignoredUntil.nonEmpty && key == KeyValue.Backspace
}
