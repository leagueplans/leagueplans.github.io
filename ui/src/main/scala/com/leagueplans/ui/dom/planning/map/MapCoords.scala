package com.leagueplans.ui.dom.planning.map

import com.leagueplans.ui.dom.planning.map.Camera.Area
import com.leagueplans.ui.model.plan.WorldPoint
import com.leagueplans.uicommon.facades.leaflet.{DivIcon, DivIconOptions, LatLngBounds}
import org.scalajs.dom

import scala.scalajs.js

/** Between game coordinates and Leaflet's */
private[map] object MapCoords {
  /** Leaflet's simple coordinates are `[y, x]`, with one map unit per game tile */
  def latLng(x: Double, y: Double): js.Tuple2[Double, Double] =
    js.Tuple2(y, x)

  def centre(point: WorldPoint): js.Tuple2[Double, Double] =
    latLng(point.x + 0.5, point.y + 0.5)

  def area(bounds: LatLngBounds): Area =
    Area(bounds.getWest(), bounds.getSouth(), bounds.getEast(), bounds.getNorth())

  def bounds(area: Area): LatLngBounds =
    new LatLngBounds(latLng(area.west, area.south), latLng(area.east, area.north))

  /** Screen angles turn clockwise from east, since y points down on screen */
  def screenAngle(a: WorldPoint, b: WorldPoint): Double =
    Math.toDegrees(Math.atan2((a.y - b.y).toDouble, (b.x - a.x).toDouble))

  /** An icon that's only its content, centred on the marker's point */
  def blankIcon(content: dom.HTMLElement): DivIcon =
    new DivIcon(new DivIconOptions {
      html = content
      className = ""
      iconSize = js.Tuple2(0, 0)
    })
}
