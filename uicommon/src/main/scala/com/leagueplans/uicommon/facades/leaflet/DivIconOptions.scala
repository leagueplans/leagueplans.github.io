package com.leagueplans.uicommon.facades.leaflet

import org.scalajs.dom.HTMLElement

import scala.scalajs.js

/** Options for a [[DivIcon]] in Leaflet 1.9, only those used so far. Anything left undefined
  * takes Leaflet's default, given in brackets.
  *
  * @see https://leafletjs.com/reference.html#divicon-option
  */
trait DivIconOptions extends js.Object {
  /** What goes inside the icon's element ("") */
  var html: js.UndefOr[String | HTMLElement] = js.undefined
  /** A class for the icon's element ("leaflet-div-icon", a white box with a border) */
  var className: js.UndefOr[String] = js.undefined
  /** The icon's size in pixels, which its element is given and centred on ([12, 12]). Zero lets
    * the content size itself around the marker's point. */
  var iconSize: js.UndefOr[js.Tuple2[Double, Double]] = js.undefined
}
