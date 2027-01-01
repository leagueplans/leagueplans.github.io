package com.leagueplans.scraper.maps

import com.leagueplans.common.model.{GameMap, GameMapLocator}
import com.leagueplans.scraper.wiki.model.MapPin

/** The game's maps besides the surface, such as "Wilderness Dungeons". They bring together pieces from
  * all over the world, so most of what they show isn't where it is in the world.
  */
final class MapSheets(maps: List[GameMap]) {
  private val sheets = maps.filterNot(_.surface).map(_.id).toSet
  private val locator = GameMapLocator(maps)

  /** Where in the world one of the wiki's maps is centred. If it's of one of the game's sheets, its point
    * is where the sheet shows it. The wiki also has maps of its own, which are of the world as it is.
    *
    * @return None if the sheet that it names shows nothing there
    */
  def toWorld(pin: MapPin): Option[MapPin] =
    pin.mapID.filter(sheets.contains) match {
      case None => Some(pin)
      case Some(sheet) =>
        locator
          .unlocate(GameMap.Point(sheet, pin.x, pin.y, pin.plane))
          .map((x, y, plane) => pin.copy(x = x, y = y, plane = plane, mapID = None))
    }
}
