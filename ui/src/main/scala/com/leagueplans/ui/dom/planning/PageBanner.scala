package com.leagueplans.ui.dom.planning

import com.leagueplans.ui.dom.plans.actions.{AsyncButton, PlanDownload}
import com.leagueplans.ui.model.plan.Plan
import com.leagueplans.ui.model.status.StatusTracker
import com.leagueplans.ui.projection.client.WorkerFailure
import com.leagueplans.ui.storage.client.PlanSubscription
import com.leagueplans.uicommon.dom.Button
import com.leagueplans.uicommon.facades.fontawesome.commontypes.IconDefinition
import com.leagueplans.uicommon.facades.fontawesome.freesolid.FreeSolid
import com.leagueplans.uicommon.utils.laminar.EventProcessorOps.handled
import com.leagueplans.uicommon.utils.laminar.FontAwesome
import com.raquo.airstream.core.{EventStream, Signal}
import com.raquo.airstream.state.Var
import com.raquo.laminar.api.{L, optionToModifier, seqToModifier, textToTextNode}
import org.scalajs.dom.window

import scala.scalajs.js
import scala.scalajs.js.annotation.JSImport

/** Says what stops a plan from working, across the top of the page. Unlike a toast, this can't be
  * dismissed, because the problem doesn't go away until the page is reloaded.
  */
object PageBanner {
  enum Reason {
    /** Changes to the plan can't be saved */
    case LostConnection(cause: String)
    /** Changes to the plan can't be saved until the player has freed up some space */
    case OutOfSpace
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
      case PlanSubscription.OutOfSpace => Some(Reason.OutOfSpace)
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
        notSaved(
          "This plan can't be saved",
          "Download it first to keep the changes you've made since, then reload the page and import the file.",
          plan,
          details = Some(cause)
        )
      // The space comes first, as the download needs some too
      case Reason.OutOfSpace =>
        notSaved(
          "This plan can't be saved, as there isn't enough space left on your computer",
          "Free up some space, then download this plan to keep the changes you've made since. After that, reload the page and import the file.",
          plan,
          details = None
        )
      // Nothing has gone wrong in these, so they're styled as warnings rather than errors
      case Reason.TakenOver =>
        warning(
          "This plan is open in a tab running a different version of the site",
          "Changes made here can't be saved. Reload the page to continue editing your plan."
        )
      case Reason.SiteUpdated =>
        warning("The site has been updated", "Reload the page to carry on.")
      case Reason.NotWorkedOut =>
        warning(
          "Your character can't be worked out, as part of the site couldn't be loaded",
          "Changes to this plan are still saved. Check your connection, then reload the page."
        )
    }

  private def notSaved(title: String, whatToDo: String, plan: Signal[Plan], details: Option[String]): L.Div =
    apply(
      Styles.error,
      FreeSolid.faCircleExclamation,
      title,
      whatToDo,
      AsyncButton("Download this plan", () => download(plan)).amend(L.cls(Styles.mainAction)),
      reloadButton(Styles.action)
    )(details)

  private def warning(title: String, whatToDo: String): L.Div =
    apply(Styles.warning, FreeSolid.faTriangleExclamation, title, whatToDo, reloadButton(Styles.mainAction))(details = None)

  // Nothing here goes through the storage worker, which may be gone
  private def download(plan: Signal[Plan]): EventStream[Unit] =
    EventStream.fromValue(()).sample(plan).flatMapSwitch(plan => PlanDownload(plan.name, PlanDownload.toExport(plan)))

  // The browser asks first if a change is still being saved. It doesn't once saving has failed, however the
  // page is reloaded.
  private def reloadButton(style: String): L.Button =
    Button(_.handled --> (_ => window.location.reload())).amend(L.cls(style), "Reload the page")

  /** @param details what's only needed when asking for help, which starts out hidden */
  private def apply(style: String, icon: IconDefinition, title: String, whatToDo: String, actions: L.Button*)(
    details: Option[String]
  ): L.Div = {
    val showsDetails = Var(false)
    L.div(
      L.cls(style),
      FontAwesome.icon(icon).amend(L.svg.cls(Styles.icon)),
      L.div(
        L.cls(Styles.text),
        // Without the details, or a screen reader would read all of it again when they're opened
        L.span(
          L.role("alert"),
          L.span(L.cls(Styles.title), title),
          whatToDo
        ),
        " ",
        details.map(text =>
          List(
            Button(_.handled --> (_ => showsDetails.update(!_))).amend(
              L.cls(Styles.detailsButton),
              L.aria.expanded <-- showsDetails,
              L.text <-- showsDetails.signal.map(if (_) "Hide details" else "Details")
            ),
            L.p(L.cls(Styles.details), L.hidden <-- showsDetails.signal.map(!_), text)
          )
        )
      ),
      L.div(L.cls(Styles.actions), actions)
    )
  }

  @js.native @JSImport("/styles/planning/pageBanner.module.css", JSImport.Default)
  private object Styles extends js.Object {
    val error: String = js.native
    val warning: String = js.native
    val icon: String = js.native
    val text: String = js.native
    val title: String = js.native
    val detailsButton: String = js.native
    val details: String = js.native
    val actions: String = js.native
    val action: String = js.native
    val mainAction: String = js.native
  }
}
