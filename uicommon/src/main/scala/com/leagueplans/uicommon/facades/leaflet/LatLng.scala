package com.leagueplans.uicommon.facades.leaflet

import scala.scalajs.js

/** A point on the map. Leaflet accepts a `[lat, lng]` pair anywhere it takes one of these. */
type LatLngExpression = LatLng | js.Tuple2[Double, Double]

// https://leafletjs.com/reference.html#latlng
@js.native
trait LatLng extends js.Object {
  val lat: Double = js.native
  val lng: Double = js.native
}
