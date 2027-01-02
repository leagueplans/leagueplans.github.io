package com.leagueplans.ui.dom.plans

import com.leagueplans.ui.dom.plans.PlanManager.State
import com.leagueplans.ui.storage.model.LoadProgress
import com.leagueplans.uicommon.dom.LoadingIcon
import com.leagueplans.uicommon.facades.fontawesome.freesolid.FreeSolid
import com.leagueplans.uicommon.utils.laminar.FontAwesome
import com.leagueplans.uicommon.utils.scala.IntOps.withCommas
import com.raquo.airstream.core.Signal
import com.raquo.laminar.api.L

import scala.scalajs.js
import scala.scalajs.js.annotation.JSImport

/** A card saying what's being read while a plan loads: the plan list, a plan, or the game data */
object LoadingStatus {
  /** How far reading the game data has got */
  enum GameData {
    case Loading, Loaded
    /** Some of it couldn't be read. It isn't asked for again until the page is reloaded. */
    case Missing
  }

  /** @param gameData how far reading the game data has got, which plans can't be shown without */
  def apply(state: Signal[State], gameData: Signal[GameData]): L.Div = {
    val isStuck = Signal.combine(state, gameData).map(isWaitingForMissingData).distinct

    L.div(
      L.cls(Styles.card),
      L.role("status"),
      L.child <-- isStuck.map {
        case true => FontAwesome.icon(FreeSolid.faTriangleExclamation).amend(L.svg.cls(Styles.warningIcon))
        case false => LoadingIcon().amend(L.svg.cls(Styles.icon))
      },
      L.div(
        L.cls(Styles.text),
        L.p(L.cls(Styles.title), L.text <-- Signal.combine(state, gameData).map(describeState)),
        L.p(
          L.cls(Styles.detail),
          L.text <-- Signal.combine(state, isStuck).flatMapSwitch {
            case (State.Opening(_, _, progress), _) => progress.map(_.map(describe).getOrElse(""))
            case (State.Updating(_, _), _) =>
              Signal.fromValue("The plan was made with an older version of the site. Updating can take a few seconds.")
            case (_, true) =>
              Signal.fromValue("The game data couldn't be loaded. Reload the page to try again.")
            case _ => Signal.fromValue("")
          }
        )
      )
    )
  }

  @js.native @JSImport("/styles/plans/loadingStatus.module.css", JSImport.Default)
  private object Styles extends js.Object {
    val card: String = js.native
    val icon: String = js.native
    val warningIcon: String = js.native
    val text: String = js.native
    val title: String = js.native
    val detail: String = js.native
  }

  private def isWaitingForMissingData(state: State, gameData: GameData): Boolean =
    (state, gameData) match {
      case (State.Open(_, _), GameData.Missing) => true
      case _ => false
    }

  private def describeState(state: State, gameData: GameData): String =
    state match {
      case State.Starting => "Finding your plans…"
      case State.Opening(_, name, _) => s"Opening “$name”…"
      case State.Updating(_, name) => s"Bringing “$name” up to date…"
      case State.Open(plan, _) if gameData == GameData.Loading => s"Loading game data for “${plan.name}”…"
      case State.Open(plan, _) if gameData == GameData.Missing => s"Couldn't show “${plan.name}”"
      case _ => "Loading…"
    }

  private def describe(progress: LoadProgress): String =
    if (progress.stepsRead < progress.totalSteps)
      s"Read ${progress.stepsRead.withCommas} of ${progress.totalSteps.withCommas} steps"
    else
      s"Read all ${progress.totalSteps.withCommas} steps. Putting the plan together…"
}
