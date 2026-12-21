package com.leagueplans.uicommon.facades.leaflet

import org.scalajs.dom.HTMLElement

import scala.scalajs.js
import scala.scalajs.js.annotation.JSImport

// https://leafletjs.com/reference.html#domevent
@js.native @JSImport("leaflet", "DomEvent")
object DomEvent extends js.Object {
  /** Stops clicks in the element from reaching the map, for something laid over it */
  def disableClickPropagation(element: HTMLElement): this.type = js.native
  /** Stops the mouse wheel in the element from zooming the map, for something laid over it */
  def disableScrollPropagation(element: HTMLElement): this.type = js.native
}
