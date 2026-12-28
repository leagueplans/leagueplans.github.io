package com.leagueplans.uicommon.facades.leaflet

import org.scalajs.dom.HTMLElement

import scala.annotation.nowarn
import scala.scalajs.js
import scala.scalajs.js.annotation.JSImport

/** A map, drawn into the given element */
// https://leafletjs.com/reference.html#map
@nowarn("msg=unused explicit parameter")
@js.native @JSImport("leaflet", "Map")
class LeafletMap(element: HTMLElement, options: MapOptions = js.native) extends Evented {
  def setView(center: LatLngExpression, zoom: Double, options: ViewOptions = js.native): this.type = js.native
  /** Centres and zooms the map so that the bounds are as large as they can be while still in view */
  def fitBounds(bounds: LatLngBounds, options: FitBoundsOptions = js.native): this.type = js.native
  def getZoom(): Double = js.native
  /** What's in view */
  def getCenter(): LatLng = js.native
  def getBounds(): LatLngBounds = js.native
  /** The map container's size, in pixels */
  def getSize(): Point = js.native
  /** Where a point on the map is, in pixels from the map container's top left */
  def latLngToContainerPoint(latLng: LatLngExpression): Point = js.native
  /** Catches up with a change to the container's size, which the map doesn't notice by itself */
  def invalidateSize(): this.type = js.native
  /** Takes the map down, with its listeners */
  def remove(): this.type = js.native
}
