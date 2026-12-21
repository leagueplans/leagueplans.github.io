package com.leagueplans.ui.dom.planning.map

import com.leagueplans.ui.storage.local.LocalStorage

object MapSettings {
  /** Mostly ahead, since that's where the plan is going */
  val default: MapSettings = MapSettings(behind = 1, ahead = 5, longHop = 128)

  /** Up to effectively the whole plan */
  val stepsRange: Range = 0 to 999
  val longHopRange: Range = 16 to 2048

  /** Remembered per browser rather than per plan, since they're about how the map reads */
  private val storageKey = "map-settings"

  def load(): MapSettings =
    LocalStorage.get(storageKey).flatMap(parse).getOrElse(default)

  def save(settings: MapSettings): Unit =
    LocalStorage.set(storageKey, format(settings))

  /** The settings as they're stored */
  private[map] def format(settings: MapSettings): String =
    s"${settings.behind},${settings.ahead},${settings.longHop}"

  /** Reads stored settings, keeping each value within its range */
  private[map] def parse(text: String): Option[MapSettings] =
    text.split(',').toList.map(_.trim.toIntOption) match {
      case List(Some(behind), Some(ahead), Some(longHop)) =>
        Some(MapSettings(clamp(behind, stepsRange), clamp(ahead, stepsRange), clamp(longHop, longHopRange)))
      case _ => None
    }

  def clamp(value: Int, range: Range): Int =
    Math.max(range.start, Math.min(range.last, value))
}

/** How much of the route around the focused step the map draws
  *
  * @param behind how many located steps before the focus have their hops drawn
  * @param ahead how many located steps after the focus have their hops drawn
  * @param longHop how far apart, in game tiles, a hop's ends are before its line fades
  */
final case class MapSettings(behind: Int, ahead: Int, longHop: Int)
