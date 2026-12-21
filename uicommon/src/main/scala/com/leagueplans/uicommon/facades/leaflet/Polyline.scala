package com.leagueplans.uicommon.facades.leaflet

import scala.annotation.nowarn
import scala.scalajs.js
import scala.scalajs.js.annotation.JSImport

// https://leafletjs.com/reference.html#polyline
@nowarn("msg=unused explicit parameter")
@js.native @JSImport("leaflet", "Polyline")
class Polyline(latLngs: js.Array[LatLngExpression], options: PolylineOptions = js.native) extends Layer
