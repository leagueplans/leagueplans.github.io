package com.leagueplans.ui.dom.footer

import com.leagueplans.ui.model.status.StatusTracker.Status
import com.leagueplans.ui.projection.client.ProjectionClient
import com.leagueplans.uicommon.facades.fontawesome.freesolid.FreeSolid
import com.leagueplans.uicommon.utils.laminar.FontAwesome
import com.raquo.airstream.core.Signal
import com.raquo.laminar.api.{L, textToTextNode}

import scala.scalajs.js
import scala.scalajs.js.annotation.JSImport

/** Says when the open plan has problems, or couldn't be checked for them. It takes no room otherwise. */
object PlanProblems {
  /** @param projection how working out the character is going
    * @param check how looking for problems is going
    */
  def apply(projection: Signal[Status], check: Signal[Status]): L.Modifier[L.HtmlElement] =
    L.child.maybe <-- Signal.combine(settled(projection), settled(check)).map(describe).distinct.map(_.map(text =>
      L.span(
        L.cls(Styles.problems),
        FontAwesome.icon(FreeSolid.faTriangleExclamation).amend(L.svg.cls(Styles.icon)),
        text
      )
    ))

  private[footer] def describe(projection: Status, check: Status): Option[String] =
    (projection, check) match {
      case (_: Status.Problem, _) => Some("Couldn't work out your character. Reload the page.")
      case (_, ProjectionClient.ProblemsFound) => Some("Problems in this plan")
      case (_, _: Status.Problem) => Some("Couldn't check this plan for problems. Reload the page.")
      case _ => None
    }

  /** Keeps the last outcome while the next is worked out, so that the text doesn't come and go with
    * every change to the plan */
  private[footer] def settled(status: Signal[Status]): Signal[Status] =
    status.scanLeft(identity)((last, next) => if (next == Status.Busy) last else next).distinct

  @js.native @JSImport("/styles/footer/planProblems.module.css", JSImport.Default)
  private object Styles extends js.Object {
    val problems: String = js.native
    val icon: String = js.native
  }
}
