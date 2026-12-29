package com.leagueplans.ui.dom.planning.section

import com.leagueplans.ui.dom.planning.map.{Atlas, Floors, LocationBar, MapIntro, MapSettings, MapSettingsPanel, MapUnavailable, MapView, PlaceSearch, PointText}
import com.leagueplans.ui.dom.planning.plan.history.UndoToasts
import com.leagueplans.ui.model.common.forest.Forest
import com.leagueplans.ui.model.plan.{Step, WorldPoint}
import com.leagueplans.ui.storage.local.PlanLocalStorage
import com.leagueplans.uicommon.dom.{Button, IconButtonModifiers, ToastHub, Tooltip}
import com.leagueplans.uicommon.dom.form.Select
import com.leagueplans.uicommon.facades.floatingui.Placement
import com.leagueplans.uicommon.utils.dom.CommandKey
import com.leagueplans.uicommon.utils.laminar.EventProcessorOps.handled
import com.leagueplans.uicommon.wrappers.floatingui.FloatingConfig
import com.raquo.airstream.core.Signal
import com.raquo.airstream.state.Var
import com.raquo.laminar.api.{L, enrichSource, eventPropToProcessor, textToTextNode}
import com.raquo.laminar.codecs.StringAsIsCodec
import org.scalajs.dom
import org.scalajs.macrotaskexecutor.MacrotaskExecutor.Implicits.global

import scala.concurrent.Future
import scala.scalajs.js
import scala.scalajs.js.annotation.JSImport

/** Where the plan's steps happen, on the game's maps, following the focused step. Ctrl+click
  * places the focused step. Over the map: which of the game's maps is on show and its floors, a
  * search for places by name, the map's settings, how to place a focused step that has no
  * location, and, until a step is placed, how to start.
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
    val indexFailed = Var[Signal[Boolean]](Signal.fromValue(false))
    val nothingLoaded = Var[Signal[Boolean]](Signal.fromValue(false))
    val drawnFloors = Var[Signal[Option[Int]]](Signal.fromValue(None))
    val unavailable = MapUnavailable.isShown(indexFailed.signal.flattenSwitch, nothingLoaded.signal.flattenSwitch)
    val settings = Var(MapSettings.load())
    /** Whether the plan's steps are drawn. Not saved: hiding them is for a quick look underneath. */
    val stepsShown = Var(true)
    /** Whether the map has been shown without the game's maps, as they couldn't be loaded */
    var mapsWereMissing = false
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
            // Otherwise the step would go somewhere that can't be seen
            stepsShown.set(true)
            if (!step.location.contains(point))
              ctx.undoToasts.report(
                if (step.location.isEmpty) "Placed the focused step" else "Moved the focused step",
                Some(PointText(point, Atlas.loaded)),
                duration = UndoToasts.brief
              )(ctx.forester.update(step.id, _.deepCopy(location = Some(point))))
          case None =>
            ctx.toasts.publish(
              ToastHub.Type.Info,
              UndoToasts.brief,
              "Focus a step to place it",
              Some(s"${CommandKey.name}+click puts the focused step where you click"),
              key = Some("place-without-focus")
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
          view match {
            case Some(view) => view.retry(force = false): Unit
            case None =>
              val made = MapView(
                host.ref,
                ctx.focusController.set,
                place,
                (atlas, map, plane) => shown.set(Shown(atlas, map, plane)),
                ctx.stepHover.onMap.set,
                ctx.tooltip
              )
              view = Some(made)
              indexFailed.set(made.indexFailed)
              nothingLoaded.set(made.nothingLoaded)
              drawnFloors.set(made.drawnFloors)
          }
          Atlas.load().foreach(_ => if (!Atlas.loaded.hasMaps) mapsWereMissing = true)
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
      Signal.combine(ctx.forester.signal, ctx.focusID, settings.signal) --> { (forest, focus, settings) =>
        latest = Some((forest, focus, settings))
        view.foreach(update)
      },
      // They can load late, such as when a step's small map asks for them again
      Atlas.signal --> (maps => view.foreach(_.useMaps(maps, late = mapsWereMissing))),
      settings.signal.changes --> MapSettings.save,
      stepsShown.signal --> (show => view.foreach(_.showSteps(show))),
      ctx.stepHover.inPlan.signal --> (step => view.foreach(_.highlight(step))),
      L.div(
        L.cls(Styles.side),
        picker(shown.signal, map => view.foreach(_.showMap(map))),
        planes(shown.signal, drawnFloors.signal.flattenSwitch, p => view.foreach(_.showPlane(p)), ctx.tooltip)
      ),
      L.div(
        L.cls(Styles.toolbar),
        PlaceSearch(place =>
          view.foreach(_.jump(WorldPoint(place.x, place.y, place.plane), PlaceSearch.zoomFor(place.kind)))
        ).amend(L.cls(Styles.search)),
        stepsButton(stepsShown, ctx),
        settingsButton(settings, ctx)
      ),
      MapIntro(
        Signal.combine(planHasLocations, unavailable).map(_ || _),
        planEmpty,
        PlanLocalStorage(ctx.openPlan.id),
        ctx.tooltip
      ),
      L.child.maybe <-- unavailable.map(Option.when(_)(MapUnavailable(retry = () =>
        Atlas.load(force = true).zip(view.fold(Future.unit)(_.retry(force = true))).map(_ => ())
      ))),
      LocationBar(focused)
    )
  }

  /** Hides the plan's steps from the map, to see and click what's under them, and shows them again */
  private def stepsButton(stepsShown: Var[Boolean], ctx: SectionContext): L.Button = {
    val label = stepsShown.signal.map(if (_) "Hide steps" else "Show steps")
    Button(_.handled --> (_ => stepsShown.update(!_))).amend(
      L.cls(Styles.settings),
      L.cls(Styles.active) <-- stepsShown.signal.map(!_),
      IconButtonModifiers.using(label, label, ctx.tooltip, Placement.bottom),
      L.svg.svg(
        L.svg.viewBox("0 0 16 16"),
        L.svg.fill("none"),
        L.svg.stroke("currentColor"),
        L.svg.strokeWidth("1.4"),
        L.svg.strokeLineCap("round"),
        L.svg.strokeLineJoin("round"),
        L.svg.svgAttr("aria-hidden", StringAsIsCodec, namespace = None)("true"),
        L.svg.path(L.svg.d("M1.5 8s2.4-4.5 6.5-4.5S14.5 8 14.5 8 12.1 12.5 8 12.5 1.5 8 1.5 8z")),
        L.svg.circle(L.svg.cx("8"), L.svg.cy("8"), L.svg.r("2")),
        L.svg.path(
          L.svg.d("M2.5 2.5l11 11"),
          L.svg.display <-- stepsShown.signal.map(if (_) "none" else "")
        )
      ),
    )
  }

  private def settingsButton(settings: Var[MapSettings], ctx: SectionContext): L.Button = {
    lazy val button: L.Button = Button(_.handled --> (_ =>
      if (ctx.popover.isOpenOn(button.ref)) ctx.popover.close()
      else ctx.popover.open(button.ref, MapSettingsPanel(settings), below = true)
    )).amend(
      L.cls(Styles.settings),
      IconButtonModifiers("Map settings", "Map settings", ctx.tooltip, Placement.bottom),
      ctx.popover.closesWithAnchor,
      L.inContext(node => L.cls(Styles.active) <-- ctx.popover.isAnchoredTo(node.ref)),
      L.svg.svg(
        L.svg.viewBox("0 0 16 16"),
        L.svg.fill("none"),
        L.svg.stroke("currentColor"),
        L.svg.strokeWidth("1.6"),
        L.svg.strokeLineCap("round"),
        L.svg.svgAttr("aria-hidden", StringAsIsCodec, namespace = None)("true"),
        L.svg.path(L.svg.d("M2 4.5h6M12 4.5h2M2 11.5h2M8 11.5h6M10 2.5v4M6 9.5v4"))
      ),
    )
    button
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
  private def planes(
    shown: Signal[Shown],
    drawn: Signal[Option[Int]],
    show: Int => Unit,
    tooltip: Tooltip
  ): L.Div = {
    val floors =
      Signal.combine(shown, drawn).map((shown, drawn) =>
        Floors.offered(shown.atlas.floors(shown.view), drawn, shown.plane)
      ).distinct
    L.div(
      L.cls(Styles.planes),
      L.display <-- floors.map(floors => if (floors > 1) "" else "none"),
      L.children <-- floors.map(floors =>
        (0 until floors).map { p =>
          val name = if (p == 0) "Ground floor" else s"Floor $p"
          Button(_.handled --> (_ => show(p))).amend(
            L.cls(Styles.plane),
            L.cls(Styles.active) <-- shown.map(_.plane == p),
            L.aria.pressed <-- shown.map(shown => (shown.plane == p).toString),
            L.aria.label(name),
            p.toString,
            tooltip.register(L.span(name), FloatingConfig.basicTooltip(Placement.right))
          )
        }
      )
    )
  }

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
    val search: String = js.native
    val settings: String = js.native
  }
}
