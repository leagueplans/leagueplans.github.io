package com.leagueplans.uicommon.facades.leaflet

import scala.scalajs.js
import scala.scalajs.js.annotation.JSImport

/** How the map's coordinates relate to pixels */
// https://leafletjs.com/reference.html#crs
@js.native
trait CRS extends js.Object

@js.native @JSImport("leaflet", "CRS")
object CRS extends js.Object {
  /** Coordinates map straight onto pixels, one unit to one pixel at zoom 0. For maps that
    * aren't of the Earth. */
  val Simple: CRS = js.native
}
