package com.leagueplans.ui.dom.planning.map

import com.leagueplans.ui.dom.planning.player.card.Card
import com.leagueplans.ui.storage.local.PlanLocalStorage
import com.leagueplans.uicommon.dom.Tooltip
import com.leagueplans.uicommon.facades.floatingui.Placement
import com.leagueplans.uicommon.utils.dom.CommandKey
import com.leagueplans.uicommon.wrappers.floatingui.FloatingConfig
import com.raquo.airstream.core.Signal
import com.raquo.airstream.state.{StrictSignal, Var}
import com.raquo.laminar.api.{L, textToTextNode}

import scala.scalajs.js
import scala.scalajs.js.annotation.JSImport

/** Over the map while none of the plan's steps are placed, which is where every plan starts: how
  * to give a step a location. The player can dismiss it, which this
  * browser remembers for that plan alone, so it's there again to help with a new one.
  */
object MapIntro {
  /** Whether it has been dismissed for a plan, as this browser last left it */
  private[map] final class Dismissal(storage: PlanLocalStorage) {
    private val dismissedVar = Var(storage.get(PlanLocalStorage.Key.MapIntroDismissed).contains("true"))
    val isDismissed: StrictSignal[Boolean] = dismissedVar.signal

    def dismiss(): Unit = {
      dismissedVar.set(true)
      storage.set(PlanLocalStorage.Key.MapIntroDismissed, "true")
    }
  }

  /** @param hidden whether any of the plan's steps has a location, or there's no map to put them on
    * @param planEmpty whether the plan has no steps at all
    * @param planStorage remembers whether it has been dismissed for the plan
    */
  def apply(
    hidden: Signal[Boolean],
    planEmpty: Signal[Boolean],
    planStorage: PlanLocalStorage,
    tooltip: Tooltip
  ): L.Div = {
    val dismissal = Dismissal(planStorage)
    L.div(
      L.cls(Styles.intro),
      L.cls(Styles.hidden) <-- Signal.combine(hidden, dismissal.isDismissed).map(_ || _),
      L.div(
        L.cls(Styles.top),
        L.div(L.cls(Styles.title), "Put your plan on the map"),
        Card.closeButton(dismissal.dismiss).amend(
          L.aria.label("Dismiss"),
          tooltip.register(L.span("Dismiss"), FloatingConfig.basicTooltip(Placement.top))
        )
      ),
      L.p(L.cls(Styles.text), s"Focus a step, then ${CommandKey.name}+click where it happens."),
      L.child.maybe <-- planEmpty.map(empty =>
        Option.when(empty)(L.p(L.cls(Styles.note), "Add a step to your plan to start."))
      )
    )
  }

  @js.native @JSImport("/styles/planning/map/mapIntro.module.css", JSImport.Default)
  private object Styles extends js.Object {
    val intro: String = js.native
    val hidden: String = js.native
    val top: String = js.native
    val title: String = js.native
    val text: String = js.native
    val note: String = js.native
  }
}
