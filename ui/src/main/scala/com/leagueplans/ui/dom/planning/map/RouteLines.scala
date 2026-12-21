package com.leagueplans.ui.dom.planning.map

import com.leagueplans.ui.dom.planning.map.Camera.Area
import com.leagueplans.ui.dom.planning.map.MapCoords.{blankIcon, centre, latLng, screenAngle}
import com.leagueplans.ui.dom.planning.map.MapScene.{Hop, Phase, Scene}
import com.leagueplans.ui.model.plan.WorldPoint
import com.leagueplans.uicommon.facades.leaflet.*
import com.raquo.laminar.api.L

import scala.collection.mutable
import scala.scalajs.js
import scala.scalajs.js.annotation.JSImport

object RouteLines {
  /** How far a long hop's fading line reaches from its marker, in pixels. Matches `.stub` in the
    * stylesheet. */
  private val stubLength = 104

  /** How far, in pixels, a move with another straight back keeps to its own right, so that both
    * show, like lanes of traffic */
  private val laneOffset = 4.0

  /** A point on the map in game tiles, which can be part of the way across one */
  private final case class Coords(x: Double, y: Double)

  /** A hop after the focus has the stylesheet's plain look, so it has no class of its own */
  private def phaseClass(phase: Phase): String =
    phase match {
      case Phase.Before => Styles.before
      case Phase.Focus => Styles.focus
      case Phase.After => ""
    }

  @js.native @JSImport("/styles/planning/map/routeLines.module.css", JSImport.Default)
  private object Styles extends js.Object {
    val focus: String = js.native
    val before: String = js.native
    val next: String = js.native
    val casing: String = js.native
    val core: String = js.native
    val earlier: String = js.native
    val revealed: String = js.native
    val stub: String = js.native
    val arrow: String = js.native
  }
}

/** The scene's hops: bright where the plan is going, orchid along the focused route, and faint
  * where it's been. Without a route, the move the plan makes next is boldest, and drawn whole
  * however long it is. A short hop is a line. A long one is the first stretch of that line at
  * each end, fading out towards the other, so that a run of teleports doesn't cover the map in
  * lines; [[reveal]] draws a place's long hops in full. A move with another straight back keeps
  * to its own right, so both show. Only the hops on the map on show are drawn. Between maps, or
  * between the surface and somewhere off it, the direction means nothing, so those hops draw no
  * line: the markers' badges say where the route goes.
  *
  * Made before the markers, so that the lines sit under them.
  */
final class RouteLines(map: LeafletMap) {
  import RouteLines.*

  private val lines = new LayerGroup().addTo(map)
  private val revealed = new LayerGroup().addTo(map)
  /** The long hops that start or end at each place drawn, by the place's index in the scene */
  private val longHops = mutable.Map.empty[Int, mutable.ListBuffer[Hop]]
  private var scene = Scene.empty
  private var pxPerTile = 1.0
  /** The hops drawn, by where they start and end, for finding a move straight back */
  private var pairs = Set.empty[(Int, Int)]

  def clear(): Unit = {
    lines.clearLayers()
    longHops.clear()
    hideRevealed()
  }

  /** @param view the map on show
    * @param longHop how far apart, in game tiles, a hop's ends are before it fades
    * @param pxPerTile the map's scale
    * @param visible the area in or near the view
    */
  def draw(scene: Scene, view: Int, longHop: Int, pxPerTile: Double, visible: Area): Unit = {
    this.scene = scene
    this.pxPerTile = pxPerTile
    // The next move is known even when it's further ahead than the hops are drawn
    val hops = scene.hops ++ scene.nextHop.filterNot(scene.hops.contains)
    pairs = hops.map(hop => (hop.from, hop.to)).toSet
    hops.foreach { hop =>
      val (from, to) = (scene.places(hop.from), scene.places(hop.to))
      val (a, b) = (from.anchor, to.anchor)
      val tiles = Math.hypot(b.x - a.x, b.y - a.y)
      if (from.side != to.side || from.side.view != view) ()
      // Zoomed out, a long hop is short on screen, and the whole line is no clutter. The next
      // move is always whole, since it's the one to follow.
      else if (!scene.nextHop.contains(hop) && tiles > longHop && tiles * pxPerTile > 2.2 * stubLength) {
        val angle = screenAngle(a, b)
        if (visible.contains(a.x, a.y)) {
          stub(a, angle, arriving = false, hop)
          longHops.getOrElseUpdate(hop.from, mutable.ListBuffer.empty) += hop
        }
        if (visible.contains(b.x, b.y)) {
          stub(b, angle + 180, arriving = true, hop)
          longHops.getOrElseUpdate(hop.to, mutable.ListBuffer.empty) += hop
        }
      } else if (visible.isCrossedBy(a, b))
        line(a, b, hop, lines, revealing = false)
    }
  }

  /** Draws the long hops that start or end at the place in full */
  def reveal(index: Int): Unit =
    longHops.get(index).foreach(_.foreach(hop =>
      line(scene.places(hop.from).anchor, scene.places(hop.to).anchor, hop, revealed, revealing = true)
    ))

  def hideRevealed(): Unit =
    revealed.clearLayers(): Unit

  /** The hop's look: its phase, and whether it's the next move */
  private def classesOf(hop: Hop): String =
    (List(phaseClass(hop.phase)) ++ Option.when(scene.nextHop.contains(hop))(Styles.next)).mkString(" ")

  private def arrowSize(hop: Hop): Double =
    if (hop.phase == Phase.Focus || scene.nextHop.contains(hop)) 9 else 7

  /** A line with a dark casing, which keeps it legible over any terrain, and an arrow halfway */
  private def line(from: WorldPoint, to: WorldPoint, hop: Hop, target: LayerGroup, revealing: Boolean): Unit = {
    val (a, b) = lane(from, to, hop)
    val dashes =
      if (revealing) Some(Styles.revealed)
      else Option.when(hop.phase == Phase.Before)(Styles.earlier)
    List(Styles.casing, Styles.core).foreach { part =>
      new Polyline(js.Array(latLng(a.x, a.y), latLng(b.x, b.y)), new PolylineOptions {
        className = (List(part, classesOf(hop)) ++ dashes).mkString(" ")
        interactive = false
      }).addTo(target)
    }
    new Marker(latLng((a.x + b.x) / 2, (a.y + b.y) / 2), new MarkerOptions {
      icon = blankIcon(arrow(s"rotate(${screenAngle(from, to)})", arrowSize(hop), hop).ref)
      interactive = false
      keyboard = false
      zIndexOffset = PlaceMarkers.underPlaces
    }).addTo(target): Unit
  }

  /** The ends of the hop's line, in tiles, at the tiles' centres. Moved to the right of its
    * direction when there's a move straight back, so that the two don't cover each other. */
  private def lane(a: WorldPoint, b: WorldPoint, hop: Hop): (Coords, Coords) = {
    val (ax, ay, bx, by) = (a.x + 0.5, a.y + 0.5, b.x + 0.5, b.y + 0.5)
    val length = Math.hypot(bx - ax, by - ay)
    if (!pairs.contains((hop.to, hop.from)) || length == 0) (Coords(ax, ay), Coords(bx, by))
    else {
      // To the right of travel on screen, where y points down, is (dy, -dx) in the game's tiles
      val shift = laneOffset / pxPerTile / length
      val (dx, dy) = ((by - ay) * shift, -(bx - ax) * shift)
      (Coords(ax + dx, ay + dy), Coords(bx + dx, by + dy))
    }
  }

  /** @param angle the screen direction of the hop's other end
    * @param arriving whether the hop ends here, so that its arrow points at the marker
    */
  private def stub(at: WorldPoint, angle: Double, arriving: Boolean, hop: Hop): Unit = {
    val element = L.div(
      L.div(L.className := s"${Styles.stub} ${classesOf(hop)}", L.transform := s"rotate(${angle}deg)"),
      arrow(s"rotate($angle) translate(${stubLength * 0.45} 0) rotate(${if (arriving) 180 else 0})", arrowSize(hop), hop)
    )
    new Marker(centre(at), new MarkerOptions {
      icon = blankIcon(element.ref)
      interactive = false
      keyboard = false
      zIndexOffset = PlaceMarkers.underPlaces
    }).addTo(lines): Unit
  }

  private def arrow(transform: String, size: Double, hop: Hop): L.Div =
    L.div(
      L.svg.svg(
        L.svg.cls(s"${Styles.arrow} ${classesOf(hop)}"),
        L.svg.width("24"),
        L.svg.height("24"),
        L.svg.viewBox("-12 -12 24 24"),
        L.svg.path(
          L.svg.transform(transform),
          L.svg.d(s"M$size,0 L${-size * 0.7},${size * 0.75} L${-size * 0.7},${-size * 0.75} Z")
        )
      )
    )
}
