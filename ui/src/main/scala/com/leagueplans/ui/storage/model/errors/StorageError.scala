package com.leagueplans.ui.storage.model.errors

import com.leagueplans.ui.model.HelpContact
import org.scalajs.dom.console

object StorageError {
  /** Plain words, followed by who to ask for help, and the detail for them to diagnose the problem from */
  def explain(plain: String, detail: String): String =
    s"$plain For help, message ${HelpContact.description}, and include this: $detail"
}

/** Something that went wrong with what's saved in the browser.
  *
  * What it says to the player is kept apart from the technical detail, which is what a screenshot or
  * the console has to show for the problem to be diagnosed. The detail never holds what's in a plan.
  */
trait StorageError {
  /** What went wrong, and what the player can do about it, without technical words */
  def plain: String

  /** What to diagnose the problem from, such as a file's name and the browser's own error */
  def detail: Option[String]

  /** What the player's shown */
  def message: String =
    detail.fold(plain)(StorageError.explain(plain, _))

  /** Records the problem in this page's console
    *
    * @param action what was being done, such as "open plan [ID]"
    */
  def log(action: String): Unit =
    console.error(s"Couldn't $action: ${detail.getOrElse(plain)}")
}
