package com.leagueplans.ui.dom.planning.map

import com.leagueplans.ui.model.plan.WorldPoint

/** Decides how the map moves to follow the focused step. Nothing here knows about Leaflet. */
object Camera {
  /** An area of the map, in game tiles. North is up, so `north` is the larger y. */
  final case class Area(west: Double, south: Double, east: Double, north: Double) {
    def width: Double = east - west
    def height: Double = north - south

    def contains(other: Area): Boolean =
      other.west >= west && other.east <= east && other.south >= south && other.north <= north

    def contains(x: Double, y: Double): Boolean =
      x >= west && x <= east && y >= south && y <= north

    /** Whether any of the straight line between the points is in the area, wherever its ends are */
    def isCrossedBy(from: WorldPoint, to: WorldPoint): Boolean = {
      // How far along the line, from 0 to 1, it's between a pair of opposite sides
      def between(start: Double, end: Double, low: Double, high: Double): (Double, Double) =
        if (start == end) { if (start >= low && start <= high) (0, 1) else (1, 0) }
        else {
          val (a, b) = ((low - start) / (end - start), (high - start) / (end - start))
          (Math.min(a, b), Math.max(a, b))
        }

      val (enterX, leaveX) = between(from.x, to.x, west, east)
      val (enterY, leaveY) = between(from.y, to.y, south, north)
      Math.max(0, Math.max(enterX, enterY)) <= Math.min(1, Math.min(leaveX, leaveY))
    }

    /** Shrinks each side by the fraction of the width or height */
    def inset(fraction: Double): Area =
      Area(west + width * fraction, south + height * fraction, east - width * fraction, north - height * fraction)
  }

  object Area {
    /** The tiles the points are on, edges included */
    def around(points: Vector[WorldPoint]): Area =
      Area(
        points.map(_.x).min,
        points.map(_.y).min,
        points.map(_.x).max + 1,
        points.map(_.y).max + 1
      )
  }

  /** The map's size on screen, in pixels */
  final case class Size(width: Double, height: Double)

  enum Move {
    case Stay
    /** Centre on the point, keeping the zoom */
    case Pan(x: Double, y: Double)
    /** Zoom out until the area fits */
    case Fit(area: Area)
  }

  /** How far inside the view's edges the route has to be to count as on show */
  private val margin = 0.08
  /** How much of the view the route may fill before the zoom changes to fit it */
  private val fill = 0.8

  /** The furthest in that shows the whole area, with the padding around it, in Leaflet's zooms,
    * where each zoom in doubles the pixels per game tile
    */
  def fittingZoom(area: Area, size: Size, padding: Int): Int = {
    val scale = Math.min(
      (size.width - 2 * padding) / Math.max(area.width, 1),
      (size.height - 2 * padding) / Math.max(area.height, 1)
    )
    Math.floor(Math.log(scale) / Math.log(2)).toInt
  }

  /** Brings the points into view. The zoom is kept unless they don't fit, and nothing moves if
    * they're all on show already.
    *
    * @param view what the map shows now
    * @param pxPerTile the map's scale
    */
  def follow(points: Vector[WorldPoint], view: Area, pxPerTile: Double, size: Size): Move =
    if (points.isEmpty) Move.Stay
    else {
      val route = Area.around(points)
      if (view.inset(margin).contains(route)) Move.Stay
      else if (route.width * pxPerTile <= size.width * fill && route.height * pxPerTile <= size.height * fill)
        Move.Pan((route.west + route.east) / 2, (route.south + route.north) / 2)
      else Move.Fit(route)
    }
}
