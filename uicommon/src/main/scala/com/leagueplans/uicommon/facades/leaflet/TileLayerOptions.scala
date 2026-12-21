package com.leagueplans.uicommon.facades.leaflet

import scala.scalajs.js

/** Options for a [[TileLayer]] in Leaflet 1.9, only those used so far. Anything left undefined
  * takes Leaflet's default, given in brackets.
  *
  * @see https://leafletjs.com/reference.html#tilelayer-option
  */
trait TileLayerOptions extends js.Object {
  /** The furthest zoom out the layer shows at (0) */
  var minZoom: js.UndefOr[Double] = js.undefined
  /** The furthest zoom in the layer shows at (18) */
  var maxZoom: js.UndefOr[Double] = js.undefined
  /** The furthest zoom out that has tiles. Further out, tiles from this zoom are scaled down. */
  var minNativeZoom: js.UndefOr[Int] = js.undefined
  /** The furthest zoom in that has tiles. Further in, tiles from this zoom are scaled up. */
  var maxNativeZoom: js.UndefOr[Int] = js.undefined
  /** Whether the tiles repeat sideways, as a map of the Earth does (false) */
  var noWrap: js.UndefOr[Boolean] = js.undefined
  /** What to show in place of a tile that fails to load (nothing, which leaves the failed image) */
  var errorTileUrl: js.UndefOr[String] = js.undefined
  /** Credit for the imagery, shown in the map's attribution control. May contain HTML. */
  var attribution: js.UndefOr[String] = js.undefined
  /** (1) */
  var opacity: js.UndefOr[Double] = js.undefined
  /** A class for the layer's element */
  var className: js.UndefOr[String] = js.undefined
}
