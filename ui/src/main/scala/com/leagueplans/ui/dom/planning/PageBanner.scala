package com.leagueplans.ui.dom.planning

import com.leagueplans.ui.model.status.StatusTracker
import com.leagueplans.ui.storage.client.PlanSubscription
import com.leagueplans.uicommon.facades.fontawesome.commontypes.IconDefinition
import com.leagueplans.uicommon.facades.fontawesome.freesolid.FreeSolid
import com.leagueplans.uicommon.utils.laminar.FontAwesome
import com.raquo.laminar.api.{L, textToTextNode}

import scala.scalajs.js
import scala.scalajs.js.annotation.JSImport

/** Says what stops a plan from working, across the top of the page. Unlike a toast, this can't be
  * dismissed, because the problem doesn't go away until the page is reloaded.
  */
object PageBanner {
  enum Reason {
    /** Changes to the plan can't be saved */
    case LostConnection(cause: String)
    /** The plan is open in a tab with another version of the site, so it can't be changed here */
    case TakenOver
    /** The site has been updated since this tab was opened, and a file that it needs has gone */
    case SiteUpdated
  }

  /** What to say, if anything is wrong. Losing changes matters most. */
  def reasonFor(storage: StatusTracker.Status, siteUpdated: Boolean): Option[Reason] =
    storage match {
      case PlanSubscription.TakenOver => Some(Reason.TakenOver)
      case problem: StatusTracker.Status.Problem => Some(Reason.LostConnection(problem.reason))
      case StatusTracker.Status.Idle | StatusTracker.Status.Busy => Option.when(siteUpdated)(Reason.SiteUpdated)
    }

  def apply(reason: Reason): L.Div =
    reason match {
      case Reason.LostConnection(cause) =>
        apply(
          Styles.error,
          FreeSolid.faCircleExclamation,
          "Lost connection with the file system. Changes to this plan can't be saved.",
          "Reload the page to reconnect. Changes made since the connection was lost won't be kept." +
            s" $cause"
        )
      // Nothing has gone wrong in these two, so they're styled as warnings rather than errors
      case Reason.TakenOver =>
        apply(
          Styles.warning,
          FreeSolid.faTriangleExclamation,
          "This plan has been opened in a tab running a different version of the site.",
          "Changes made here can't be saved. Reload this page to continue editing it."
        )
      case Reason.SiteUpdated =>
        apply(
          Styles.warning,
          FreeSolid.faTriangleExclamation,
          "The site has been updated.",
          "Reload the page to carry on."
        )
    }

  private def apply(style: String, icon: IconDefinition, title: String, detail: String): L.Div =
    L.div(
      L.cls(style),
      L.role("alert"),
      FontAwesome.icon(icon).amend(L.svg.cls(Styles.icon)),
      L.div(
        L.p(L.cls(Styles.title), title),
        L.p(L.cls(Styles.detail), detail)
      )
    )

  @js.native @JSImport("/styles/planning/pageBanner.module.css", JSImport.Default)
  private object Styles extends js.Object {
    val error: String = js.native
    val warning: String = js.native
    val icon: String = js.native
    val title: String = js.native
    val detail: String = js.native
  }
}
