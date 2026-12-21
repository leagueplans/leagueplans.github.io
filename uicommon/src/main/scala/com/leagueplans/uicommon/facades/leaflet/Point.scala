package com.leagueplans.uicommon.facades.leaflet

import scala.scalajs.js

// https://leafletjs.com/reference.html#point
@js.native
trait Point extends js.Object {
  val x: Double = js.native
  val y: Double = js.native
}
