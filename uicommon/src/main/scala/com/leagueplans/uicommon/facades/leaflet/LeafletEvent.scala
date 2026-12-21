package com.leagueplans.uicommon.facades.leaflet

import scala.scalajs.js

// https://leafletjs.com/reference.html#event-objects
@js.native
trait LeafletEvent extends js.Object {
  val `type`: String = js.native
  val target: js.Any = js.native
}
