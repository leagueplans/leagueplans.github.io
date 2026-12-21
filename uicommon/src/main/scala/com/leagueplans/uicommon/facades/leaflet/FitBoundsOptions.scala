package com.leagueplans.uicommon.facades.leaflet

import scala.scalajs.js

/** Options for [[LeafletMap.fitBounds]], only those used so far. Anything left undefined takes
  * Leaflet's default, given in brackets.
  *
  * @see https://leafletjs.com/reference.html#fitbounds-options
  */
trait FitBoundsOptions extends ViewOptions {
  /** Room to leave around the bounds, in pixels, sideways and up and down ([0, 0]) */
  var padding: js.UndefOr[js.Tuple2[Double, Double]] = js.undefined
  /** The furthest zoom in it may go to (the map's) */
  var maxZoom: js.UndefOr[Double] = js.undefined
}
