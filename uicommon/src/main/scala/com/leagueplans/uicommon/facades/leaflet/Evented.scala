package com.leagueplans.uicommon.facades.leaflet

import scala.scalajs.js
import scala.scalajs.js.annotation.JSImport

// https://leafletjs.com/reference.html#evented
@js.native @JSImport("leaflet", "Evented")
abstract class Evented extends js.Object {
  /** Listens for an event, such as "click" or "zoomend". `E` is the event's type, which depends
    * on the event: mouse events are [[LeafletMouseEvent]]s. */
  def on[E <: LeafletEvent](`type`: String, fn: js.Function1[E, Unit]): this.type = js.native
  def off[E <: LeafletEvent](`type`: String, fn: js.Function1[E, Unit]): this.type = js.native
}
