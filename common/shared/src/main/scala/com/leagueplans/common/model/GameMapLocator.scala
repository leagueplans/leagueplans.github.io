package com.leagueplans.common.model

import com.leagueplans.common.model.GameMap.{Piece, Point}

object GameMapLocator {
  private val squareSize = 64
  private val zoneSize = 8

  /** A piece's tiles at one level, keyed by its corner in pieces of its size */
  private final case class Key(x: Int, y: Int, level: Int)

  private def key(x: Int, y: Int, level: Int, size: Int): Key =
    Key(Math.floorDiv(x, size), Math.floorDiv(y, size), level)
}

/** Says where a point in the game world is on the game's maps, and back.
  *
  * No part of the world is on more than one map, so each point is on one map or none. A zone is
  * looked up before a square, since it's the more particular of the two.
  */
final class GameMapLocator(maps: List[GameMap]) {
  import GameMapLocator.*

  private def bySource(size: Int, pieces: GameMap => List[Piece]): Map[Key, (GameMap, Piece)] =
    (for {
      map <- maps
      piece <- pieces(map)
      level <- piece.minLevel until piece.minLevel + piece.levels
    } yield key(piece.sourceX, piece.sourceY, level, size) -> (map, piece)).toMap

  private def byDisplay(size: Int, pieces: GameMap => List[Piece]): Map[(Int, Key), Piece] =
    (for {
      map <- maps
      piece <- pieces(map)
      floor <- 0 until piece.levels
    } yield (map.id, key(piece.displayX, piece.displayY, floor, size)) -> piece).toMap

  private val zonesBySource = bySource(zoneSize, _.zones)
  private val squaresBySource = bySource(squareSize, _.squares)
  private val zonesByDisplay = byDisplay(zoneSize, _.zones)
  private val squaresByDisplay = byDisplay(squareSize, _.squares)

  /** Where a point in the game world is shown, if it's on a map */
  def locate(x: Int, y: Int, plane: Int): Option[Point] =
    zonesBySource.get(key(x, y, plane, zoneSize))
      .orElse(squaresBySource.get(key(x, y, plane, squareSize)))
      .map((map, piece) => Point(map.id, x - piece.sourceX + piece.displayX, y - piece.sourceY + piece.displayY, plane - piece.minLevel))

  /** Where in the game world a point on a map is, if the map shows anything there
    *
    * @return the point's x, y and plane
    */
  def unlocate(point: Point): Option[(Int, Int, Int)] =
    zonesByDisplay.get((point.map, key(point.x, point.y, point.plane, zoneSize)))
      .orElse(squaresByDisplay.get((point.map, key(point.x, point.y, point.plane, squareSize))))
      .map(piece => (point.x - piece.displayX + piece.sourceX, point.y - piece.displayY + piece.sourceY, point.plane + piece.minLevel))
}
