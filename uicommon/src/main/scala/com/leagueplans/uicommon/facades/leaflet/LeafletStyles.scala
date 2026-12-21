package com.leagueplans.uicommon.facades.leaflet

import scala.scalajs.js
import scala.scalajs.js.annotation.JSImport

/** Leaflet's stylesheet, which a map needs to lay out its panes and tiles. Referencing this
  * object is enough to have it bundled. */
@js.native @JSImport("leaflet/dist/leaflet.css", JSImport.Namespace)
object LeafletStyles extends js.Object
