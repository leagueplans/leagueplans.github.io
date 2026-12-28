package com.leagueplans.ui.dom.planning

import com.leagueplans.ui.dom.plans.actions.{AsyncButton, PlanDownload}
import com.leagueplans.ui.model.plan.Plan
import com.leagueplans.ui.model.status.StatusTracker
import com.leagueplans.ui.projection.client.WorkerFailure
import com.leagueplans.ui.storage.client.PlanSubscription
import com.leagueplans.uicommon.facades.fontawesome.commontypes.IconDefinition
import com.leagueplans.uicommon.facades.fontawesome.freesolid.FreeSolid
import com.leagueplans.uicommon.utils.laminar.FontAwesome
import com.raquo.airstream.core.{EventStream, Signal}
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
    /** Something that's needed to work out the plan couldn't be loaded. Changes to it are still saved. */
    case NotWorkedOut
  }

  /** What to say, if anything is wrong. Losing changes matters most. */
  def reasonFor(storage: StatusTracker.Status, projectionFailure: Option[WorkerFailure]): Option[Reason] =
    storage match {
      case PlanSubscription.TakenOver => Some(Reason.TakenOver)
      case problem: StatusTracker.Status.Problem => Some(Reason.LostConnection(problem.reason))
      case StatusTracker.Status.Idle | StatusTracker.Status.Busy =>
        projectionFailure.map {
          case WorkerFailure.ScriptMissing => Reason.SiteUpdated
          case WorkerFailure.NotLoaded => Reason.NotWorkedOut
        }
    }

  /** @param plan the plan as it is on the page, for downloading when it can't be saved */
  def apply(reason: Reason, plan: Signal[Plan]): L.Div =
    reason match {
      case Reason.LostConnection(cause) =>
        apply(
          Styles.error,
          FreeSolid.faCircleExclamation,
          "Lost connection with the file system. Changes to this plan can't be saved.",
          "Reload the page to reconnect. To keep the changes made since the connection was lost, download the plan" +
            s" first, then import the file. $cause"
        ).amend(
          AsyncButton("Download this plan", () => download(plan)).amend(L.cls(Styles.action))
        )
      // Nothing has gone wrong in these, so they're styled as warnings rather than errors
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
      case Reason.NotWorkedOut =>
        apply(
          Styles.warning,
          FreeSolid.faTriangleExclamation,
          "Your character can't be worked out, as part of the site couldn't be loaded.",
          "Changes to this plan are still saved. Check your connection, then reload the page."
        )
    }

  // Nothing here goes through the storage worker, which may be gone
  private def download(plan: Signal[Plan]): EventStream[Unit] =
    EventStream.fromValue(()).sample(plan).flatMapSwitch(plan => PlanDownload(plan.name, PlanDownload.toExport(plan)))

  private def apply(style: String, icon: IconDefinition, title: String, detail: String): L.Div =
    L.div(
      L.cls(style),
      L.role("alert"),
      FontAwesome.icon(icon).amend(L.svg.cls(Styles.icon)),
      L.div(
        L.cls(Styles.text),
        L.p(L.cls(Styles.title), title),
        L.p(L.cls(Styles.detail), detail)
      )
    )

  @js.native @JSImport("/styles/planning/pageBanner.module.css", JSImport.Default)
  private object Styles extends js.Object {
    val error: String = js.native
    val warning: String = js.native
    val icon: String = js.native
    val text: String = js.native
    val title: String = js.native
    val detail: String = js.native
    val action: String = js.native
  }
}
