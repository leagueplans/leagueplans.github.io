package com.leagueplans.uicommon.facades.leaflet

import scala.scalajs.js

/** Options for a [[Marker]] in Leaflet 1.9, only those used so far. Anything left undefined takes
  * Leaflet's default, given in brackets.
  *
  * @see https://leafletjs.com/reference.html#marker-option
  */
trait MarkerOptions extends js.Object {
  /** What the marker looks like (Leaflet's blue pin, which needs images this app doesn't ship) */
  var icon: js.UndefOr[DivIcon] = js.undefined
  /** Whether the marker can be reached with the keyboard and clicked with Enter (true) */
  var keyboard: js.UndefOr[Boolean] = js.undefined
  /** Whether the marker takes mouse events, or lets them through to the map (true) */
  var interactive: js.UndefOr[Boolean] = js.undefined
  /** Raises the marker above others by this much, or lowers it if negative (0). Markers further
    * south are otherwise drawn on top. */
  var zIndexOffset: js.UndefOr[Int] = js.undefined
}
