package com.leagueplans.ui.dom.planning.map

object MapSettings {
  /** Mostly ahead, since that's where the plan is going */
  val default: MapSettings = MapSettings(behind = 1, ahead = 5, longHop = 128)
}

/** How much of the route around the focused step the map draws
  *
  * @param behind how many located steps before the focus have their hops drawn
  * @param ahead how many located steps after the focus have their hops drawn
  * @param longHop how far apart, in game tiles, a hop's ends are before its line fades
  */
final case class MapSettings(behind: Int, ahead: Int, longHop: Int)
