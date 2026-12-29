package com.leagueplans.uicommon.facades.leaflet

import scala.scalajs.js

/** Options for a [[LeafletMap]] in Leaflet 1.9, only those used so far. Anything left undefined
  * takes Leaflet's default, given in brackets.
  *
  * @see https://leafletjs.com/reference.html#map-option
  */
trait MapOptions extends js.Object {
  /** How coordinates relate to pixels (Web Mercator, for maps of the Earth) */
  var crs: js.UndefOr[CRS] = js.undefined
  /** The furthest zoom out (that of the lowest layer) */
  var minZoom: js.UndefOr[Double] = js.undefined
  /** The furthest zoom in (that of the highest layer) */
  var maxZoom: js.UndefOr[Double] = js.undefined
  /** Whether the map shows + and − buttons (true) */
  var zoomControl: js.UndefOr[Boolean] = js.undefined
  /** Whether the map credits its layers' sources (true) */
  var attributionControl: js.UndefOr[Boolean] = js.undefined
  /** Zoom levels are rounded to a multiple of this (1). Zero allows any level. */
  var zoomSnap: js.UndefOr[Double] = js.undefined
  /** Whether the map checks its element's size whenever the window is resized (true). The window then
    * keeps hold of the map until the map is removed. */
  var trackResize: js.UndefOr[Boolean] = js.undefined
  /** Whether the map can be dragged (true) */
  var dragging: js.UndefOr[Boolean] = js.undefined
  /** Whether the map carries on moving for a moment after it's dragged (true) */
  var inertia: js.UndefOr[Boolean] = js.undefined
  /** Whether the mouse wheel zooms the map (true) */
  var scrollWheelZoom: js.UndefOr[Boolean] = js.undefined
  /** Whether a double click zooms in (true) */
  var doubleClickZoom: js.UndefOr[Boolean] = js.undefined
  /** Whether Shift and a drag zooms to the area dragged over (true) */
  var boxZoom: js.UndefOr[Boolean] = js.undefined
  /** Whether a pinch zooms (true) */
  var touchZoom: js.UndefOr[Boolean] = js.undefined
  /** Whether the map takes focus and moves with the arrow keys (true) */
  var keyboard: js.UndefOr[Boolean] = js.undefined
}
