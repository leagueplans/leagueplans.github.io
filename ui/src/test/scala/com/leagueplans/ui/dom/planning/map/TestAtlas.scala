package com.leagueplans.ui.dom.planning.map

import com.leagueplans.common.model.GameMap.{Link, Piece, Point}
import com.leagueplans.common.model.{GameMap, GameMaps}

/** Two of the game's maps: a square of the surface, and a cellar with two floors under it, shown
  * at the same coordinates as that square so that nothing can mix the two up by where they are.
  * The world north of the cellar is on no map.
  */
object TestAtlas {
  val surface = 0
  val cellar = 7

  val atlas: Atlas = Atlas(GameMaps(
    List(
      GameMap(cellar, "Cellar", surface = false, Point(cellar, 3210, 3210, 0), List(Piece(3200, 9600, 0, 2, 3200, 3200)), List.empty),
      GameMap(surface, "Gielinor Surface", surface = true, Point(surface, 3220, 3220, 0), List(Piece(3200, 3200, 0, 4, 3200, 3200)), List.empty)
    ),
    List(Link(Point(surface, 3205, 3205, 0), Point(cellar, 3205, 3205, 0)))
  ))
}
