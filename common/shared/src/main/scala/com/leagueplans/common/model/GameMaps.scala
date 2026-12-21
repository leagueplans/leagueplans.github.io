package com.leagueplans.common.model

import io.circe.generic.semiauto.deriveCodec
import io.circe.{Codec, Decoder, Encoder}

object GameMaps {
  /** Where the map tiles publish the game maps, relative to the tiles' root */
  val fileName = "maps.json"

  /** What isn't on any of the game's maps, such as instances and unused areas, given its own
    * tiles as if it were a map. It shows the world's own layout and planes. */
  val elsewhere: Int = -1

  /** Where a map's own tiles are published, relative to the tiles' root, laid out as the root's
    * are, with an index of their own. Each map has them, the surface and [[elsewhere]] included,
    * holding only what that map shows. Elsewhere's are apart from the game's maps, under a name
    * that says what they hold. */
  def directory(map: Int): String =
    if (map == elsewhere) "unmapped" else s"maps/$map"

  given Codec[GameMaps] = deriveCodec
}

/** The game's own world maps, and the entrances that link one to another.
  *
  * The map tiles publish this as [[GameMaps.fileName]]. The app reads it, so it's a published
  * format: fields may be added, never renamed or removed.
  */
final case class GameMaps(maps: List[GameMap], links: List[GameMap.Link])

object GameMap {
  /** Game tiles along a side of a map square, which is the region the map tiles draw one of at
    * the native zoom */
  val squareSize = 64

  /** Game tiles along a side of a zone */
  val zoneSize = 8

  /** A square of the game world that a map shows somewhere of its own: a 64 × 64 map square or an
    * 8 × 8 zone. Its source levels, from `minLevel`, are shown as the map's floors from 0.
    *
    * Published as `[sourceX, sourceY, minLevel, levels, displayX, displayY]`, in game tiles, since
    * a map can have thousands.
    */
  final case class Piece(sourceX: Int, sourceY: Int, minLevel: Int, levels: Int, displayX: Int, displayY: Int)

  object Piece {
    given Encoder[Piece] =
      Encoder[List[Int]].contramap(piece =>
        List(piece.sourceX, piece.sourceY, piece.minLevel, piece.levels, piece.displayX, piece.displayY)
      )

    given Decoder[Piece] =
      Decoder[List[Int]].emap {
        case List(sourceX, sourceY, minLevel, levels, displayX, displayY) =>
          Right(Piece(sourceX, sourceY, minLevel, levels, displayX, displayY))
        case other =>
          Left(s"Not a map piece: $other")
      }
  }

  /** A point on one of the game's maps, as the map shows it */
  final case class Point(map: Int, x: Int, y: Int, plane: Int)

  object Point {
    given Codec[Point] = deriveCodec
  }

  /** An entrance on one map that the game links to a point on another */
  final case class Link(from: Point, to: Point)

  object Link {
    given Codec[Link] = deriveCodec
  }

  given Codec[GameMap] = deriveCodec
}

/** One of the game's own world maps.
  *
  * @param surface whether it's the map of the surface, which shows the world as it is
  * @param start where the game opens the map, as the map shows it
  * @param squares the 64 × 64 map squares it shows
  * @param zones the 8 × 8 zones it shows, apart from its squares
  */
final case class GameMap(
  id: Int,
  name: String,
  surface: Boolean,
  start: GameMap.Point,
  squares: List[GameMap.Piece],
  zones: List[GameMap.Piece]
) {
  /** How many floors the map shows */
  def floors: Int =
    (squares.iterator ++ zones.iterator).map(_.levels).maxOption.getOrElse(1)
}
