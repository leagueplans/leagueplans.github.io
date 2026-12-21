package com.leagueplans.uicommon.facades.leaflet

import scala.annotation.nowarn
import scala.scalajs.js
import scala.scalajs.js.annotation.JSImport

// https://leafletjs.com/reference.html#latlngbounds
@nowarn("msg=unused explicit parameter")
@js.native @JSImport("leaflet", "LatLngBounds")
class LatLngBounds(corner1: LatLngExpression, corner2: LatLngExpression) extends js.Object {
  def getSouth(): Double = js.native
  def getNorth(): Double = js.native
  def getWest(): Double = js.native
  def getEast(): Double = js.native
  def contains(latLng: LatLngExpression): Boolean = js.native
  /** These bounds grown on every side by the given share of their size, or shrunk if negative */
  def pad(bufferRatio: Double): LatLngBounds = js.native
}
