package com.leagueplans.ui.dom

import com.leagueplans.uicommon.utils.scala.StringOps.takeWhole

/** How a short message names a plan or a step: in quotes, and cut short, so that a long name doesn't
  * take over the message */
object QuotedName {
  private val maxLength = 60

  /** @param name a plan's name, or a step's description, of which only the first line is used */
  def apply(name: String): String =
    s"“${shorten(name)}”"

  private def shorten(name: String): String = {
    val firstLine = name.linesIterator.nextOption().getOrElse("")
    if (firstLine.length <= maxLength && firstLine == name) firstLine else s"${firstLine.takeWhole(maxLength).trim}…"
  }
}
