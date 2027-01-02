package com.leagueplans.ui.dom.planning.map

import com.leagueplans.ui.dom.planning.map.MapCoords.{blankIcon, centre}
import com.leagueplans.ui.dom.planning.map.MapScene.{Badge, Move, Phase, Place, Scene}
import com.leagueplans.ui.model.plan.WorldPoint
import com.leagueplans.uicommon.dom.Tooltip
import com.leagueplans.uicommon.facades.floatingui.Placement
import com.leagueplans.uicommon.facades.leaflet.*
import com.leagueplans.uicommon.wrappers.floatingui.FloatingConfig
import com.raquo.laminar.api.{L, StringSeqValueMapper, eventPropToProcessor, nodeOptionToModifier, seqToModifier, textToTextNode}
import org.scalajs.dom

import scala.scalajs.js
import scala.scalajs.js.annotation.JSImport

object PlaceMarkers {
  /** What the pointer does to a marker */
  trait Handler {
    def entered(place: Place, index: Int): Unit
    def left(): Unit
    def clicked(place: Place, event: LeafletMouseEvent): Unit
    /** A badge was clicked: show the point, on its map and floor */
    def followed(view: Int, point: WorldPoint): Unit
    /** A marker's floor badge was clicked */
    def floorChosen(plane: Int): Unit
  }

  /** How a place is marked, beyond its phase.
    *
    * @param first whether the focused route's first stop is here, which the dot marks
    * @param since whether this is where the plan last was before a focused step with no location
    * @param next whether it's where the plan goes next after the focus
    * @param upcoming whether it's among the places the plan goes to soon after the focus
    * @param badge where the route changes level here, if it does
    * @param mapMove where the route goes to or comes from on another map, and that map's name, if
    *                it does
    */
  final case class Marks(
    first: Boolean,
    since: Boolean,
    next: Boolean,
    upcoming: Boolean,
    badge: Option[Badge],
    mapMove: Option[(Move, String)] = None
  )

  /** All that a marker shows, and what its handler is told
    *
    * @param index the place's index in the scene
    * @param plane the floor on show
    */
  private final case class Shown(place: Place, index: Int, plane: Int, badgesShown: Boolean, marks: Marks)

  private def phaseClass(phase: Phase): String =
    phase match {
      case Phase.Before => Styles.before
      case Phase.Focus => Styles.focus
      case Phase.After => Styles.after
    }

  /** For the other markers on the map, the route's arrows and the entrances, to keep them under
    * every place's marker, whose offsets [[zIndexOf]] keeps above this */
  private[map] val underPlaces = -10000

  /** Nearer in the plan is higher, so the focus and where it goes next are never hidden */
  private def zIndexOf(place: Place, marks: Marks): Int =
    if (place.phase == Phase.Focus) 10000 + (if (marks.first) 1000 else 0)
    else if (marks.since || marks.next) 5000
    else if (marks.upcoming) 2500
    else if (place.phase == Phase.After) 0
    else -5000

  /** The stairs, with an arrow over them pointing the way the move goes */
  private[map] def stairs(up: Boolean): L.SvgElement =
    L.svg.svg(
      L.svg.viewBox("0 0 24 24"),
      L.svg.fill("none"),
      L.svg.stroke("currentColor"),
      L.svg.strokeWidth("2.4"),
      L.svg.strokeLineJoin("miter"),
      L.svg.strokeLineCap("square"),
      L.svg.path(L.svg.d(
        if (up) "M2 22H9V15H16V8H22 M3.5 9.5L9.5 3.5 M5.5 3.5H9.5V7.5"
        else "M2 8H8V15H15V22H22 M14.5 3.5L20.5 9.5 M16.5 9.5H20.5V5.5"
      ))
    )

  /** What a badge on the map does, shown beside it while the pointer is over it */
  private[map] def label(text: String, tooltip: Tooltip): L.Modifier[L.HtmlElement] =
    List(L.aria.label := text, tooltip.register(L.span(text), FloatingConfig.basicTooltip(Placement.top)))

  /** A folded map, for a move to another of the game's maps */
  private[map] def foldedMap: L.SvgElement =
    L.svg.svg(
      L.svg.viewBox("0 0 24 24"),
      L.svg.fill("none"),
      L.svg.stroke("currentColor"),
      L.svg.strokeWidth("2.2"),
      L.svg.strokeLineJoin("round"),
      L.svg.path(L.svg.d("M3 6.5L9 4L15 6.5L21 4V17.5L15 20L9 17.5L3 20Z M9 4V17.5 M15 6.5V20"))
    )

  @js.native @JSImport("/styles/planning/map/placeMarkers.module.css", JSImport.Default)
  private object Styles extends js.Object {
    val marker: String = js.native
    val place: String = js.native
    val before: String = js.native
    val focus: String = js.native
    val after: String = js.native
    val since: String = js.native
    val highlighted: String = js.native
    val next: String = js.native
    val upcoming: String = js.native
    val dot: String = js.native
    val rest: String = js.native
    val count: String = js.native
    val badges: String = js.native
    val badge: String = js.native
    val floor: String = js.native
  }
}

/** A marker for each of the scene's places. The focused route's first stop is an orchid dot with a
  * halo, and its other stops are orchid pills numbered from 1 after it; a place holding the first
  * stop and others shows the dot in the end of their pill. Where the plan goes next is ringed, the
  * places soon after are bright, the rest of the plan ahead is outlined, and where it's been is
  * dim. Beside a marker, stairs say the route changes level there, or that the marker is on
  * another floor than the one on show, and a folded map says the route goes to another map.
  *
  * @param tooltip shows what each badge does
  */
final class PlaceMarkers(map: LeafletMap, handler: PlaceMarkers.Handler, tooltip: Tooltip) {
  import PlaceMarkers.*

  /** The markers drawn, by all that they show */
  private val drawn = DrawnMarkers[Shown](map)
  /** The places with a marker, by their index in the scene */
  private var places = Set.empty[Int]

  /** Draws markers for the scene's places at the indices, keeping those that would look the same. So
    * panning only draws the places coming into view, and moving to another step only draws the few
    * that it changes.
    *
    * @param plane the floor on show
    * @param badgesShown whether to draw the markers' badges, which zoomed out would be clutter
    */
  def show(scene: Scene, plane: Int, badgesShown: Boolean, indices: Iterator[Int], marks: Int => Marks): Unit = {
    val shown = indices.map(index => Shown(scene.places(index), index, plane, badgesShown, marks(index))).toSet
    places = shown.map(_.index)
    drawn.show(shown)(marker => draw(marker.place, marker.index, marker.plane, marker.badgesShown, marker.marks))
  }

  def isDrawn(index: Int): Boolean =
    places.contains(index)

  def clear(): Unit = {
    drawn.clear()
    places = Set.empty
  }

  /** Picks out the markers of the places, among those drawn, and only those */
  def highlight(indices: Set[Int]): Unit =
    drawn.foreach((marker, element) => element.classList.toggle(Styles.highlighted, indices.contains(marker.index)): Unit)

  /** @param index the place's index in the scene */
  private def draw(place: Place, index: Int, plane: Int, badgesShown: Boolean, marks: Marks): DrawnMarkers.Drawn = {
    val root = L.renderDetached(
      L.div(
        L.cls(Styles.marker),
        body(place, marks),
        Option.when(badgesShown)(badges(place, index, plane, marks)).flatten
      ),
      activateNow = true
    )
    val element = root.ref
    val marker =
      new Marker(centre(place.anchor), new MarkerOptions {
        icon = blankIcon(element)
        keyboard = false
        zIndexOffset = zIndexOf(place, marks)
      })
    // Leaflet tells of the pointer entering the marker, not of it moving within; a badge says
    // what it does itself, so the place's card waits for the marker's body
    marker.on[LeafletMouseEvent]("mouseover", event => if (!onBadge(event.originalEvent.target)) handler.entered(place, index))
    marker.on[LeafletMouseEvent]("mouseout", _ => handler.left())
    marker.on[LeafletMouseEvent]("click", handler.clicked(place, _))
    DrawnMarkers.Drawn(marker, root)
  }

  private def body(place: Place, marks: Marks): List[L.Element] =
    if (place.phase == Phase.Focus) {
      val (shown, more) = MapScene.pillOf(place.stops)
      val pill = Option.when(shown.nonEmpty)(
        L.div(
          L.cls(Styles.place, Styles.focus),
          L.cls(Styles.rest) := marks.first,
          shown.mkString(", "),
          Option.when(more > 0)(L.span(L.cls(Styles.count), s"+$more"))
        )
      )
      pill.toList ++ Option.when(marks.first || pill.isEmpty)(L.div(L.cls(Styles.dot)))
    } else
      List(
        L.div(
          L.cls(Styles.place, phaseClass(place.phase)),
          L.cls(Styles.upcoming) := marks.next || marks.upcoming,
          L.cls(Styles.next) := marks.next,
          L.cls(Styles.since) := marks.since
        )
      )

  /** A floor badge when the marker is on another floor than the one on show, then the route's:
    * stairs for a change of level, and a folded map for a move to another map */
  private def badges(place: Place, index: Int, plane: Int, marks: Marks): Option[L.Div] = {
    val floor = Option.when(place.anchor.plane != plane)(
      badge(
        place,
        index,
        List(Styles.floor),
        s"On floor ${place.anchor.plane}",
        () => handler.floorChosen(place.anchor.plane)
      )(stairs(up = place.anchor.plane > plane), L.span(place.anchor.plane.toString))
    )
    val route = marks.badge.map(stairsBadge =>
      badge(
        place,
        index,
        List(phaseClass(stairsBadge.follow.phase)),
        s"The route ${if (stairsBadge.follow.leaves) "goes" else "comes"} ${if (stairsBadge.follow.up) "up" else "down"} ${if (stairsBadge.follow.leaves) "from" else "to"} here",
        () => handler.followed(place.side.view, stairsBadge.follow.other)
      )(stairsBadge.ways.map(stairs)*)
    )
    val otherMap = marks.mapMove.map((move, name) =>
      badge(
        place,
        index,
        List(phaseClass(move.phase)),
        if (move.leaves) s"The route goes to $name from here" else s"The route comes here from $name",
        () => handler.followed(move.otherView, move.other)
      )(foldedMap)
    )
    Option.when(floor.nonEmpty || route.nonEmpty || otherMap.nonEmpty)(L.div(L.cls(Styles.badges), floor, route, otherMap))
  }

  private def onBadge(target: dom.EventTarget): Boolean =
    target match {
      case element: dom.Element => element.closest(s".${Styles.badge}") != null
      case _ => false
    }

  /** Clickable without the click reaching the marker, which would focus its step. While the
    * pointer is on it, its tooltip says what it does and the place's card closes, so that the two
    * don't overlap; back on the marker's body, the card opens again. The click is listened for
    * directly, since Leaflet stops Laminar's listener from seeing it. A click that places a step does
    * reach the marker. */
  private def badge(place: Place, index: Int, classes: List[String], title: String, onClick: () => Unit)(
    content: L.Modifier[L.Div]*
  ): L.Div = {
    val element = L.div(
      L.cls((Styles.badge :: classes)*),
      content,
      label(title, tooltip),
      L.onMouseEnter --> (_ => handler.left()),
      L.onMouseLeave --> (event =>
        event.relatedTarget match {
          case to: dom.Element if !onBadge(to) && to.closest(s".${Styles.marker}") != null => handler.entered(place, index)
          case _ => ()
        }
      )
    )
    element.ref.addEventListener("click", (event: dom.MouseEvent) => if (!MapView.isPlacing(event)) {
      event.stopPropagation()
      onClick()
    })
    element
  }
}
