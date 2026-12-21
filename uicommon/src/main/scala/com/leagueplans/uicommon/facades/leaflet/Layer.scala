package com.leagueplans.uicommon.facades.leaflet

import scala.scalajs.js
import scala.scalajs.js.annotation.JSImport

// https://leafletjs.com/reference.html#layer
@js.native @JSImport("leaflet", "Layer")
abstract class Layer extends Evented {
  def addTo(target: LeafletMap | LayerGroup): this.type = js.native
  /** Takes the layer off whatever it was added to */
  def remove(): this.type = js.native
}
