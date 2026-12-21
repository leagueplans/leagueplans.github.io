package com.leagueplans.ui.dom.planning.map

import com.leagueplans.ui.model.plan.Step
import com.leagueplans.uicommon.utils.dom.CommandKey
import com.raquo.airstream.core.Signal
import com.raquo.laminar.api.{L, textToTextNode}

import scala.scalajs.js
import scala.scalajs.js.annotation.JSImport

/** Along the bottom of the map while the focused step has no location: how to give it one. A
  * placed step's location is in the step details pane, so the bar has nothing to say about it.
  */
object LocationBar {
  def apply(focused: Signal[Option[Step]]): L.Div =
    L.div(
      L.cls(Styles.bar),
      L.cls(Styles.hidden) <-- focused.map(!_.exists(_.location.isEmpty)).distinct,
      s"${CommandKey.name}+click the map to place a step"
    )

  @js.native @JSImport("/styles/planning/map/locationBar.module.css", JSImport.Default)
  private object Styles extends js.Object {
    val bar: String = js.native
    val hidden: String = js.native
  }
}
