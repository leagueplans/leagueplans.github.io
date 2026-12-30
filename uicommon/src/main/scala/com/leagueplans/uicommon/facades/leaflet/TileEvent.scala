package com.leagueplans.uicommon.facades.leaflet

import org.scalajs.dom.HTMLImageElement

import scala.scalajs.js

/** What a [[TileLayer]] tells of one of its tiles: that it has loaded, or couldn't */
// https://leafletjs.com/reference.html#tileevent
@js.native
trait TileEvent extends LeafletEvent {
  val tile: HTMLImageElement = js.native
}
