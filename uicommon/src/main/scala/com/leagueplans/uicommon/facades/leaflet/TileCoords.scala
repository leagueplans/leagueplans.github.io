package com.leagueplans.uicommon.facades.leaflet

import scala.scalajs.js

/** A tile's position in its zoom's grid of tiles, as [[TileLayer.getTileUrl]] is given it */
@js.native
trait TileCoords extends Point {
  val z: Int = js.native
}
