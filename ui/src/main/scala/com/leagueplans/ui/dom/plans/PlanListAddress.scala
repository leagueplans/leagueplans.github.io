package com.leagueplans.ui.dom.plans

import com.leagueplans.ui.dom.plans.PlanManager.State
import org.scalajs.dom.{URLSearchParams, window}

/** An address, such as `/?plans`, that lists the plans rather than opening one. It's a way out for
  * someone whose last plan stops the page from working, since the site would open it again on every
  * visit. Nothing links to it, so it has to be given to them. */
object PlanListAddress {
  private val param = "plans"

  def isIn(query: String): Boolean =
    new URLSearchParams(query).has(param)

  /** The query without the request, keeping the rest of it */
  def removeFrom(query: String): String = {
    val params = new URLSearchParams(query)
    params.delete(param)
    if (params.toString.isEmpty) "" else s"?$params"
  }

  def isRequested: Boolean =
    isIn(window.location.search)

  /** Takes the request out of the address once a plan is being opened, so that a reload opens it */
  def leaveWhenOpening(state: State): Unit =
    state match {
      case _: (State.Opening | State.Updating | State.Open) if isRequested =>
        window.history.replaceState(
          null, "", s"${window.location.pathname}${removeFrom(window.location.search)}${window.location.hash}"
        )
      case _ => ()
    }
}
