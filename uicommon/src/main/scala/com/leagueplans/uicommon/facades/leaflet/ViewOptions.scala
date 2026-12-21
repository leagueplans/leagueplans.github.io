package com.leagueplans.uicommon.facades.leaflet

import scala.scalajs.js

/** Options for moving a [[LeafletMap]]'s view, only those used so far. Anything left undefined
  * takes Leaflet's default, given in brackets.
  *
  * @see https://leafletjs.com/reference.html#zoom/pan-options
  */
trait ViewOptions extends js.Object {
  /** Whether the move is animated (animated when the new view is close enough) */
  var animate: js.UndefOr[Boolean] = js.undefined
}
