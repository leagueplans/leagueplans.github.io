package com.leagueplans.uicommon.facades.leaflet

import scala.annotation.nowarn
import scala.scalajs.js
import scala.scalajs.js.annotation.JSImport

// https://leafletjs.com/reference.html#marker
@nowarn("msg=unused explicit parameter")
@js.native @JSImport("leaflet", "Marker")
class Marker(latLng: LatLngExpression, options: MarkerOptions = js.native) extends Layer
