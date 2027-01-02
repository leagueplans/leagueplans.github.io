package com.leagueplans.ui.dom.planning.map

import com.leagueplans.common.model.TileKey
import com.leagueplans.ui.dom.planning.map.Camera.Area
import com.leagueplans.ui.dom.planning.map.MapCoords.{area, blankIcon, bounds, centre, latLng}
import com.leagueplans.ui.dom.planning.map.PinGroups.{Group, Pin}
import com.leagueplans.ui.model.plan.WorldPoint
import com.leagueplans.uicommon.dom.Tooltip
import com.leagueplans.uicommon.facades.floatingui.Placement
import com.leagueplans.uicommon.facades.leaflet.*
import com.leagueplans.uicommon.utils.scala.IntOps.withCommas
import com.leagueplans.uicommon.wrappers.floatingui.FloatingConfig
import com.raquo.airstream.core.Signal
import com.raquo.airstream.state.Var
import com.raquo.laminar.api.{L, componentToInserter, eventPropToProcessor, textToTextNode}
import org.scalajs.dom

import scala.scalajs.js
import scala.scalajs.js.annotation.JSImport

/** A map with a pin for each of a set of things in the game, on the game's map that shows it. Pins that
  * would overlap merge into one with a number, which zooms in on them when clicked. The other maps
  * with pins on them are listed underneath. */
object PinnedMap {
  /** Where a map was left */
  final case class Position(view: Int, x: Double, y: Double, zoom: Double)

  /** A place marked for bearings, which does nothing when clicked
    *
    * @param isHere whether it's where the player is, rather than another place of interest
    */
  final case class Landmark(name: String, point: WorldPoint, isHere: Boolean)

  /** @param pins what's on the map, and where in the world. The map moves to take them in when where
    *             they are changes.
    * @param position where the map is, for it to open there again
    * @param label what a pin, or several merged into one, is called
    * @param describe what's shown while the pointer is over a pin, or several merged into one
    * @param onPick told about the pin that was clicked, or about several that are too close to tell apart
    * @param footer anything to put opposite the list of other maps
    */
  def apply[T](
    pins: Signal[List[(T, WorldPoint)]],
    landmarks: Signal[List[Landmark]],
    position: Var[Option[Position]],
    label: Seq[T] => String,
    describe: Seq[T] => L.HtmlElement,
    onPick: (Seq[T], dom.MouseEvent) => Unit,
    tooltip: Tooltip,
    footer: L.Modifier[L.HtmlElement] = L.emptyMod
  ): L.Div = {
    // Nothing's drawn until the game's maps have loaded, or failed to, as the pins depend on them
    val atlas = Atlas.file.state.map(state => state.toOption.orElse(Option.when(state.hasFailed)(Atlas.empty))).distinct
    val placed = Signal.combine(atlas, pins, landmarks).map {
      case (Some(atlas), pins, landmarks) => Some(Scene(
        atlas,
        pins.map((value, point) => at(value, point, atlas)),
        landmarks.map(landmark => at(landmark, landmark.point, atlas))
      ))
      case (None, _, _) => None
    }
    var shown = Option.empty[Shown[T]]

    L.div(
      L.cls(Styles.container),
      L.div(
        L.cls(Styles.map),
        L.onMountUnmountCallbackWithState(
          mount = context => {
            Atlas.load(): Unit
            val map = Shown(context.thisNode.ref, position, label, describe, onPick, tooltip)
            shown = Some(map)
            val drawing = placed.foreach(_.foreach(map.show))(using context.owner)
            val observer = new dom.ResizeObserver((_, _) => map.resized())
            observer.observe(context.thisNode.ref)
            () => { drawing.kill(); observer.disconnect(); shown = None; map.remove() }
          },
          unmount = (_, remove) => remove.foreach(_())
        ),
        L.div(
          L.cls(Styles.zoom),
          zoomButton("+", "Zoom in", () => shown.foreach(_.zoomBy(1))),
          zoomButton("−", "Zoom out", () => shown.foreach(_.zoomBy(-1)))
        )
      ),
      L.div(
        L.cls(Styles.bar),
        L.div(
          L.cls(Styles.others),
          L.children <-- Signal.combine(placed, position.signal.map(_.map(_.view)).distinct).map {
            case (Some(scene), Some(view)) =>
              PinGroups.counts(scene.pins, scene.atlas.views).filter(_._1 != view) match {
                case Nil => List.empty
                case others =>
                  L.span(L.cls(Styles.othersLabel), "Also in:") :: others.map((other, count) =>
                    L.button(
                      L.cls(Styles.other),
                      L.tpe("button"),
                      scene.atlas.name(other),
                      L.span(L.cls(Styles.count), count.withCommas),
                      L.onClick --> (_ => shown.foreach(_.open(other)))
                    )
                  )
              }
            case _ => List.empty
          }
        ),
        footer
      )
    )
  }

  private def zoomButton(symbol: String, name: String, onClick: () => Unit): L.Button =
    L.button(
      L.tpe("button"),
      L.aria.label(name),
      symbol,
      L.onClick --> (_ => onClick()),
      // Two quick clicks would zoom the map under it as well
      L.onDblClick.stopPropagation --> (_ => ())
    )

  private def at[T](value: T, world: WorldPoint, atlas: Atlas): Pin[T] = {
    val (view, point) = atlas.project(world)
    Pin(value, view, point)
  }

  private final case class Scene[T](atlas: Atlas, pins: List[Pin[T]], landmarks: List[Pin[Landmark]])

  /** How much room is left around the pins when they're fitted to, in pixels */
  private val fitPadding = 30

  /** The map itself, while it's on the page */
  private final class Shown[T](
    host: dom.HTMLElement,
    position: Var[Option[Position]],
    label: Seq[T] => String,
    describe: Seq[T] => L.HtmlElement,
    onPick: (Seq[T], dom.MouseEvent) => Unit,
    tooltip: Tooltip
  ) {
    // Referenced so that the stylesheet is bundled
    private val _ = LeafletStyles

    private val map = new LeafletMap(host, new MapOptions {
      crs = CRS.Simple
      minZoom = TileKey.minZoom
      maxZoom = PlaneTiles.maxZoom
      zoomControl = false
      attributionControl = false
      // Half levels, as a whole one can leave the pins in the middle of a lot of empty map
      zoomSnap = 0.5
      // Zoomed out, a flick would send the whole world out of view
      inertia = false
      trackResize = false
    })
    private val floors = Floors(map)
    private val landmarks = DrawnMarkers[Pin[Landmark]](map)
    private val groups = DrawnMarkers[Group[T]](map)
    private var scene = Option.empty[Scene[T]]
    private var view = Atlas.elsewhere
    /** Whether the pins are still to be fitted to, as the map has no size to fit them in yet */
    private var toFit = false
    /** Whether the map has been told where to be, before which nothing can be drawn on it */
    private var isPlaced = false

    map.on[LeafletEvent]("moveend", _ => {
      isPlaced = true
      host.classList.toggle(Styles.closeUp, map.getZoom() >= TileKey.nativeZoom): Unit
      savePosition()
      render()
    })

    def show(next: Scene[T]): Unit = {
      val moved = scene.map(points) match {
        // Opening again, where it was left
        case None => position.now().filter(left => next.pins.exists(_.view == left.view)) match {
          case Some(left) =>
            scene = Some(next)
            switchTo(left.view)
            map.setView(latLng(left.x, left.y), left.zoom, new ViewOptions { animate = false })
            false
          case None => true
        }
        case Some(before) => before != points(next)
      }
      scene = Some(next)
      if (moved) {
        // Most are on the surface
        val views = PinGroups.counts(next.pins, next.atlas.views)
        views.find((view, _) => next.atlas.isSurface(view)).orElse(views.maxByOption(_._2)).foreach((view, _) => open(view))
      }
      render()
    }

    private def points(scene: Scene[T]): Set[(Int, WorldPoint)] =
      scene.pins.map(pin => (pin.view, pin.point)).toSet

    /** Shows another of the game's maps, taking in all of the pins on it */
    def open(newView: Int): Unit = {
      switchTo(newView)
      fit()
    }

    private def switchTo(newView: Int): Unit = {
      view = newView
      scene.foreach(scene => floors.show(PlaneTiles.base(view, scene.atlas), newPlane = 0))
    }

    private def fit(): Unit = {
      val size = map.getSize()
      val points = scene.toVector.flatMap(_.pins).filter(_.view == view).map(_.point)
      toFit = size.x <= 0 || size.y <= 0
      if (!toFit && points.nonEmpty) fitTo(points, TileKey.nativeZoom)
    }

    private def fitTo(points: Vector[WorldPoint], furthestIn: Int): Unit =
      map.fitBounds(bounds(Area.around(points)), new FitBoundsOptions {
        animate = false
        padding = js.Tuple2(fitPadding, fitPadding)
        maxZoom = furthestIn.toDouble
      }): Unit

    def resized(): Unit = {
      map.invalidateSize()
      if (toFit) fit()
    }

    def zoomBy(levels: Int): Unit =
      if (scene.nonEmpty) map.setView(map.getCenter(), map.getZoom() + levels)

    private def savePosition(): Unit = {
      val middle = map.getCenter()
      position.set(Some(Position(view, middle.lng, middle.lat, map.getZoom())))
    }

    private def render(): Unit =
      if (isPlaced) scene.foreach { scene =>
        val visible = area(map.getBounds().pad(0.15))
        landmarks.show(scene.landmarks.filter(pin => pin.view == view && visible.contains(pin.point.x, pin.point.y)).toSet)(drawLandmark)
        groups.show(
          PinGroups(scene.pins.filter(_.view == view), Math.pow(2, map.getZoom()))
            .filter(group => visible.contains(group.x, group.y))
            .toSet
        )(drawGroup)
      }

    private def drawGroup(group: Group[T]): DrawnMarkers.Drawn = {
      val values = group.pins.map(_.value)
      val isOne = values.sizeIs == 1
      val root = L.renderDetached(
        L.div(
          L.button(
            L.cls(Styles.pin),
            L.cls(Styles.several) := !isOne,
            L.tpe("button"),
            L.aria.label(label(values)),
            Option.unless(isOne)(values.size.withCommas).getOrElse(""),
            // Only made once it's needed, as there can be hundreds of pins
            tooltip.register(L.div(L.onMountInsert(_ => describe(values))), FloatingConfig.basicTooltip(Placement.top, offset = 6))
          )
        ),
        activateNow = true
      )
      val marker = new Marker(latLng(group.x, group.y), new MarkerOptions {
        icon = blankIcon(root.ref)
        keyboard = false
      })
      // Leaflet's own event, as it leaves out the click that ends a drag
      marker.on[LeafletMouseEvent]("click", event =>
        if (!isOne && canSplit(group)) fitTo(group.pins.map(_.point), PlaneTiles.maxZoom)
        else onPick(values, event.originalEvent)
      )
      DrawnMarkers.Drawn(marker, root)
    }

    private def canSplit(group: Group[T]): Boolean =
      map.getZoom() < PlaneTiles.maxZoom && PinGroups(group.pins, Math.pow(2, PlaneTiles.maxZoom)).sizeIs > 1

    private def drawLandmark(pin: Pin[Landmark]): DrawnMarkers.Drawn = {
      val landmark = pin.value
      val root = L.renderDetached(
        L.div(
          L.div(
            L.cls(if (landmark.isHere) Styles.here else Styles.landmark),
            tooltip.register(
              if (landmark.isHere) L.div(L.strong("This step"), L.div(landmark.name)) else L.div(s"Step: ${landmark.name}"),
              FloatingConfig.basicTooltip(Placement.top, offset = 6)
            )
          )
        ),
        activateNow = true
      )
      val marker = new Marker(centre(pin.point), new MarkerOptions {
        icon = blankIcon(root.ref)
        keyboard = false
        zIndexOffset = if (landmark.isHere) 10000 else -10000
      })
      DrawnMarkers.Drawn(marker, root)
    }

    def remove(): Unit = {
      groups.clear()
      landmarks.clear()
      floors.remove()
      map.remove(): Unit
    }
  }

  @js.native @JSImport("/styles/planning/map/pinnedMap.module.css", JSImport.Default)
  private object Styles extends js.Object {
    val container: String = js.native
    val map: String = js.native
    val closeUp: String = js.native
    val zoom: String = js.native
    val bar: String = js.native
    val others: String = js.native
    val othersLabel: String = js.native
    val other: String = js.native
    val count: String = js.native
    val pin: String = js.native
    val several: String = js.native
    val landmark: String = js.native
    val here: String = js.native
  }
}
