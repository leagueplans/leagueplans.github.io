package com.leagueplans.ui.dom.planning.section

import com.leagueplans.ui.dom.planning.map.{Atlas, LocationBar, MapIntro, MapSettings, MapView, PlaceSearch, PointText}
import com.leagueplans.ui.dom.planning.plan.history.UndoToasts
import com.leagueplans.ui.model.common.forest.Forest
import com.leagueplans.ui.model.plan.{Step, WorldPoint}
import com.leagueplans.uicommon.dom.{Button, ToastHub, Tooltip}
import com.leagueplans.uicommon.dom.form.Select
import com.leagueplans.uicommon.facades.floatingui.Placement
import com.leagueplans.uicommon.utils.dom.CommandKey
import com.leagueplans.uicommon.utils.laminar.EventProcessorOps.handled
import com.leagueplans.uicommon.wrappers.floatingui.FloatingConfig
import com.raquo.airstream.core.Signal
import com.raquo.airstream.state.Var
import com.raquo.laminar.api.{L, enrichSource, eventPropToProcessor, textToTextNode}
import org.scalajs.dom

import scala.scalajs.js
import scala.scalajs.js.annotation.JSImport

/** Where the plan's steps happen, on the game's maps, following the focused step. Ctrl+click
  * places the focused step. Over the map: which of the game's maps is on show and its floors, a
  * search for places by name, how to place a focused step that has no location, and, until a
  * step is placed, how to start.
  */
object MapSection {
  /** What the map shows: the game's maps, and the map and floor on show */
  private final case class Shown(atlas: Atlas, view: Int, plane: Int)

  def apply(ctx: SectionContext): L.Div = {
    val shown = Var(Shown(Atlas.empty, Atlas.elsewhere, 0))
    /** Whether Ctrl (or Cmd) is held, so that a click would place the focused step */
    val placing = Var(false)
    val host = L.div(L.cls(Styles.map))
    var view = Option.empty[MapView]
    var latest = Option.empty[(Forest[Step.ID, Step], Option[Step.ID], MapSettings)]

    val focused = Signal.combine(ctx.forester.signal, ctx.focusID).map((forest, id) => id.flatMap(forest.nodes.get))
    val planHasLocations = ctx.forester.signal.map(_.nodes.valuesIterator.exists(_.location.nonEmpty)).distinct
    val planEmpty = ctx.forester.signal.map(_.nodes.isEmpty).distinct

    def update(view: MapView): Unit =
      latest.foreach((forest, focus, settings) => view.update(forest, focus, settings))

    def place(point: WorldPoint): Unit =
      latest.foreach((forest, focus, _) =>
        focus.flatMap(forest.nodes.get) match {
          case Some(step) =>
            if (!step.location.contains(point)) {
              ctx.forester.update(step.id, _.deepCopy(location = Some(point)))
              ctx.undoToasts.report(
                if (step.location.isEmpty) "Placed the focused step" else "Moved the focused step",
                Some(PointText(point, Atlas.loaded)),
                duration = UndoToasts.brief
              )
            }
          case None =>
            ctx.toasts.publish(
              ToastHub.Type.Info,
              UndoToasts.brief,
              "Focus a step to place it",
              Some(s"${CommandKey.name}+click puts the focused step where you click")
            )
        }
      )

    def trackPlacing(event: dom.ModifierKeyEvent): Unit =
      placing.set(MapView.isPlacing(event))

    L.div(
      L.cls(Styles.section),
      L.cls(Styles.placing) <-- Signal.combine(placing.signal, ctx.focusID).map(_ && _.nonEmpty),
      host.amend(L.onMouseMove --> (trackPlacing(_))),
      L.onMountUnmountCallbackWithState(
        mount = _ => {
          // Leaflet needs its element on the page, so the map is made when it's first shown
          if (view.isEmpty)
            view = Some(MapView(
              host.ref,
              ctx.focusController.set,
              place,
              (atlas, map, plane) => shown.set(Shown(atlas, map, plane)),
              ctx.stepHover.onMap.set,
              ctx.tooltip
            ))
          val observer = new dom.ResizeObserver((_, _) => view.foreach(_.resized()))
          observer.observe(host.ref)
          observer
        },
        unmount = (_, observer) => {
          observer.foreach(_.disconnect())
          view.foreach(_.hidden())
          placing.set(false)
        }
      ),
      L.documentEvents(_.onKeyDown) --> (trackPlacing(_)),
      L.documentEvents(_.onKeyUp) --> (trackPlacing(_)),
      L.documentEvents(_.onKeyDown.filter(_.key == "Escape")) --> (_ => view.foreach(_.unpin())),
      L.windowEvents(_.onBlur) --> (_ => placing.set(false)),
      // Only while the section is on show, so the map does nothing while it's hidden
      Signal.combine(ctx.forester.signal, ctx.focusID) --> { (forest, focus) =>
        latest = Some((forest, focus, MapSettings.default))
        view.foreach(update)
      },
      ctx.stepHover.inPlan.signal --> (step => view.foreach(_.highlight(step))),
      L.div(
        L.cls(Styles.side),
        picker(shown.signal, map => view.foreach(_.showMap(map))),
        planes(shown.signal, p => view.foreach(_.showPlane(p)), ctx.tooltip)
      ),
      L.div(
        L.cls(Styles.toolbar),
        PlaceSearch(place =>
          view.foreach(_.jump(WorldPoint(place.x, place.y, place.plane), PlaceSearch.zoomFor(place.kind)))
        )
      ),
      MapIntro(planHasLocations, planEmpty),
      LocationBar(focused)
    )
  }

  /** Which of the game's maps is on show. Hidden until they've loaded, if they ever do. */
  private def picker(shown: Signal[Shown], show: Int => Unit): L.Div =
    Select.dropdown(
      shown.map(_.atlas).distinct.map(atlas =>
        List(Select.Group(None, atlas.views.map(view => Select.Opt(view, atlas.name(view)))))
      ),
      shown.map(_.view),
      L.Observer(show),
      ariaLabel = Some("Map")
    ).amend(
      L.cls(Styles.picker),
      L.display <-- shown.map(shown => if (shown.atlas.views.isEmpty) "none" else "")
    )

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
    val placing: String = js.native
    val map: String = js.native
    val side: String = js.native
    val picker: String = js.native
    val planes: String = js.native
    val plane: String = js.native
    val active: String = js.native
    val toolbar: String = js.native
  }
}
