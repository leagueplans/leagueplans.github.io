package com.leagueplans.ui.dom.plans

import scala.scalajs.js.Date

/** Says when a plan was last edited */
object EditedText {
  /** "today, 21:14", "yesterday, 09:02", or "2 Oct 2026", in the user's time zone. Follows "Edited". */
  def format(edited: Date, now: Date): String = {
    val daysAgo = Math.round((startOfDay(now) - startOfDay(edited)) / millisPerDay)
    def time = f"${edited.getHours().toInt}%02d:${edited.getMinutes().toInt}%02d"
    if (daysAgo <= 0) s"today, $time"
    else if (daysAgo == 1) s"yesterday, $time"
    else s"${edited.getDate().toInt} ${months(edited.getMonth().toInt)} ${edited.getFullYear().toInt}"
  }

  private val millisPerDay = 24 * 60 * 60 * 1000.0
  private val months = Vector("Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec")

  // Days aren't all 24 hours long, so the difference is rounded to whole days
  private def startOfDay(date: Date): Double =
    new Date(date.getFullYear().toInt, date.getMonth().toInt, date.getDate().toInt).getTime()
}
