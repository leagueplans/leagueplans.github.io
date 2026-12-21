package com.leagueplans.uicommon.facades.leaflet

import scala.annotation.nowarn
import scala.scalajs.js
import scala.scalajs.js.annotation.JSImport

/** Layers handled as one, such as everything that's redrawn together */
// https://leafletjs.com/reference.html#layergroup
@nowarn("msg=unused explicit parameter")
@js.native @JSImport("leaflet", "LayerGroup")
class LayerGroup(layers: js.Array[Layer] = js.native) extends Layer {
  def addLayer(layer: Layer): this.type = js.native
  def removeLayer(layer: Layer): this.type = js.native
  def clearLayers(): this.type = js.native
}
