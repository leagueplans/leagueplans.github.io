package com.leagueplans.ui.dom.planning.map

import com.leagueplans.uicommon.utils.dom.CommandKey
import com.raquo.airstream.core.Signal
import com.raquo.laminar.api.{L, textToTextNode}

import scala.scalajs.js
import scala.scalajs.js.annotation.JSImport

/** Over the map while none of the plan's steps are placed, which is where every plan starts: how
  * to give a step a location.
  */
object MapIntro {
  /** @param anyPlaced whether any of the plan's steps has a location
    * @param planEmpty whether the plan has no steps at all
    */
  def apply(anyPlaced: Signal[Boolean], planEmpty: Signal[Boolean]): L.Div =
    L.div(
      L.cls(Styles.intro),
      L.cls(Styles.hidden) <-- anyPlaced,
      L.div(L.cls(Styles.title), "Put your plan on the map"),
      L.p(L.cls(Styles.text), s"Focus a step, then ${CommandKey.name}+click where it happens."),
      L.child.maybe <-- planEmpty.map(empty =>
        Option.when(empty)(L.p(L.cls(Styles.note), "Add a step to your plan to start."))
      )
    )

  @js.native @JSImport("/styles/planning/map/mapIntro.module.css", JSImport.Default)
  private object Styles extends js.Object {
    val intro: String = js.native
    val hidden: String = js.native
    val title: String = js.native
    val text: String = js.native
    val note: String = js.native
  }
}
