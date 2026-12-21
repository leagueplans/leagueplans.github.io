package com.leagueplans.uicommon.facades.leaflet

import scala.scalajs.js

/** Options for a [[Polyline]] in Leaflet 1.9, only those used so far. Anything left undefined
  * takes Leaflet's default, given in brackets.
  *
  * A line's colour, width and dashes can be set by options too, but a stylesheet can set them
  * from the class instead, through `stroke`, `stroke-width` and `stroke-dasharray`.
  *
  * @see https://leafletjs.com/reference.html#path-option
  */
trait PolylineOptions extends js.Object {
  /** A class for the line's SVG path */
  var className: js.UndefOr[String] = js.undefined
  /** Whether the line takes mouse events, or lets them through to the map (true) */
  var interactive: js.UndefOr[Boolean] = js.undefined
}
