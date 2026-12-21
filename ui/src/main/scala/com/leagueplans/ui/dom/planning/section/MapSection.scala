package com.leagueplans.ui.dom.planning.section

import com.leagueplans.ui.dom.planning.map.{Atlas, MapSettings, MapView}
import com.leagueplans.ui.model.common.forest.Forest
import com.leagueplans.ui.model.plan.Step
import com.leagueplans.uicommon.dom.{Button, Tooltip}
import com.leagueplans.uicommon.facades.floatingui.Placement
import com.leagueplans.uicommon.utils.laminar.EventProcessorOps.handled
import com.leagueplans.uicommon.wrappers.floatingui.FloatingConfig
import com.raquo.airstream.core.Signal
import com.raquo.airstream.state.Var
import com.raquo.laminar.api.{L, enrichSource, textToTextNode}
import org.scalajs.dom

import scala.scalajs.js
import scala.scalajs.js.annotation.JSImport

/** Where the plan's steps happen, following the focused step. Over the map: the floors.
  */
object MapSection {
  /** What the map shows: the game's maps, and the map and floor on show */
  private final case class Shown(atlas: Atlas, view: Int, plane: Int)

  def apply(ctx: SectionContext): L.Div = {
    val shown = Var(Shown(Atlas.empty, Atlas.elsewhere, 0))
    val host = L.div(L.cls(Styles.map))
    var view = Option.empty[MapView]
    var latest = Option.empty[(Forest[Step.ID, Step], Option[Step.ID], MapSettings)]

    def update(view: MapView): Unit =
      latest.foreach((forest, focus, settings) => view.update(forest, focus, settings))

    L.div(
      L.cls(Styles.section),
      host,
      L.onMountUnmountCallbackWithState(
        mount = _ => {
          // Leaflet needs its element on the page, so the map is made when it's first shown
          if (view.isEmpty)
            view = Some(MapView(
              host.ref,
              ctx.focusController.set,
              (atlas, map, plane) => shown.set(Shown(atlas, map, plane)),
              ctx.tooltip
            ))
          val observer = new dom.ResizeObserver((_, _) => view.foreach(_.resized()))
          observer.observe(host.ref)
          observer
        },
        unmount = (_, observer) => {
          observer.foreach(_.disconnect())
        }
      ),
      // Only while the section is on show, so the map does nothing while it's hidden
      Signal.combine(ctx.forester.signal, ctx.focusID) --> { (forest, focus) =>
        latest = Some((forest, focus, MapSettings.default))
        view.foreach(update)
      },
      L.div(
        L.cls(Styles.side),
        planes(shown.signal, p => view.foreach(_.showPlane(p)), ctx.tooltip)
      )
    )
  }

  /** The floors of the map on show, when it has more than one */
  private def planes(shown: Signal[Shown], show: Int => Unit, tooltip: Tooltip): L.Div =
    L.div(
      L.cls(Styles.planes),
      L.display <-- shown.map(shown => if (shown.atlas.floors(shown.view) > 1) "" else "none"),
      L.children <-- shown.map(shown => shown.atlas.floors(shown.view)).distinct.map(floors =>
        (0 until floors).map(p =>
          Button(_.handled --> (_ => show(p))).amend(
            L.cls(Styles.plane),
            L.cls(Styles.active) <-- shown.map(_.plane == p),
            L.aria.pressed <-- shown.map(shown => (shown.plane == p).toString),
            p.toString,
            tooltip.register(
              L.span(if (p == 0) "Ground floor" else s"Floor $p"),
              FloatingConfig.basicTooltip(Placement.right)
            )
          )
        )
      )
    )

  @js.native @JSImport("/styles/planning/section/mapSection.module.css", JSImport.Default)
  private object Styles extends js.Object {
    val section: String = js.native
    val map: String = js.native
    val side: String = js.native
    val planes: String = js.native
    val plane: String = js.native
    val active: String = js.native
  }
}
