package com.leagueplans.uicommon.facades.leaflet

import scala.annotation.nowarn
import scala.scalajs.js
import scala.scalajs.js.annotation.JSImport

/** Images laid out in a grid, such as a map's imagery.
  *
  * @param urlTemplate where each tile is, with `{z}`, `{x}` and `{y}` standing for the tile's
  *                    [[TileCoords]]
  */
// https://leafletjs.com/reference.html#tilelayer
@nowarn("msg=unused explicit parameter")
@js.native @JSImport("leaflet", "TileLayer")
class TileLayer(urlTemplate: String, options: TileLayerOptions = js.native) extends Layer {
  /** Where to load a tile from. A subclass can override this to choose its own URLs. */
  def getTileUrl(coords: TileCoords): String = js.native
  def setOpacity(opacity: Double): this.type = js.native
  /** Loads every tile again */
  def redraw(): this.type = js.native
}
