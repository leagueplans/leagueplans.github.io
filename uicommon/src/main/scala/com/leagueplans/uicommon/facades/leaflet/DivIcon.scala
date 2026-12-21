package com.leagueplans.uicommon.facades.leaflet

import scala.annotation.nowarn
import scala.scalajs.js
import scala.scalajs.js.annotation.JSImport

/** A marker's look, made of HTML rather than an image */
// https://leafletjs.com/reference.html#divicon
@nowarn("msg=unused explicit parameter")
@js.native @JSImport("leaflet", "DivIcon")
class DivIcon(options: DivIconOptions = js.native) extends js.Object
