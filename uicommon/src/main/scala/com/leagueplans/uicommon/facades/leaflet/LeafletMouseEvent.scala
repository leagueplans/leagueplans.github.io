package com.leagueplans.uicommon.facades.leaflet

import org.scalajs.dom.MouseEvent

import scala.scalajs.js

// https://leafletjs.com/reference.html#mouseevent
@js.native
trait LeafletMouseEvent extends LeafletEvent {
  /** Where on the map the event happened */
  val latlng: LatLng = js.native
  /** Where the event happened, in pixels from the map container's top left */
  val containerPoint: Point = js.native
  val originalEvent: MouseEvent = js.native
}
