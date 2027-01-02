package com.leagueplans.taskimporter

import org.scalajs.dom.window

object DecisionPause {
  /** Longer than most double clicks, and too short to get in the way of a real decision */
  private val milliseconds = 500

  def apply(): DecisionPause =
    new DecisionPause(milliseconds, () => window.performance.now())
}

/** A short wait after each decision, in which others are ignored. The next task's buttons take the
  * place of the last one's as soon as it's decided, so the second click of a double click would
  * decide a task that nobody has seen.
  *
  * @param now the time in milliseconds
  */
final class DecisionPause(milliseconds: Int, now: () => Double) {
  private var lastDecision = Option.empty[Double]

  /** Whether to take a decision made now, in which case the wait starts again */
  def allows(): Boolean = {
    val time = now()
    val allowed = lastDecision.forall(time - _ >= milliseconds)
    if (allowed) lastDecision = Some(time)
    allowed
  }
}
