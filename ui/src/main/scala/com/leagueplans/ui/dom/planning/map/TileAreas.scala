package com.leagueplans.ui.dom.planning.map

import com.leagueplans.common.model.{GameMap, TileIndex, TileKey}
import com.leagueplans.ui.dom.planning.map.Camera.Area

import scala.collection.mutable

/** The areas a view's tiles show, from its tile index */
object TileAreas {
  /** The bounds of the largest area among the tiles: the most regions that share sides. The
    * whole of it is worth showing, since a region of it can be mostly empty. Ties go to the area
    * furthest west, then furthest north.
    *
    * @param regions the tiles at [[TileKey.nativeZoom]], each showing one region
    */
  def largest(regions: Set[TileIndex.Position]): Option[Area] = {
    val unseen = mutable.Set.from(regions)
    val areas = mutable.ListBuffer.empty[Vector[TileIndex.Position]]
    // Sorted so that ties are settled the same way whatever order the set has
    regions.toVector.sortBy(position => (position.x, position.y)).foreach { start =>
      if (unseen.remove(start)) {
        val area = mutable.ArrayBuffer(start)
        var next = 0
        while (next < area.size) {
          val at = area(next)
          List((1, 0), (-1, 0), (0, 1), (0, -1)).foreach { (dx, dy) =>
            val neighbour = TileIndex.Position(at.x + dx, at.y + dy)
            if (unseen.remove(neighbour)) area += neighbour
          }
          next += 1
        }
        areas += area.toVector
      }
    }
    areas.maxByOption(_.size).map { area =>
      val size = GameMap.squareSize.toDouble
      // A tile at the native zoom is region (x, -y - 1), as TileKey.ofRegion has it
      Area(
        west = area.map(_.x).min * size,
        south = (-area.map(_.y).max - 1) * size,
        east = (area.map(_.x).max + 1) * size,
        north = -area.map(_.y).min * size
      )
    }
  }

  /** The tiles at the native zoom that show the ground floor, from an index */
  def groundRegions(tiles: Map[TileIndex.Layer, Set[TileIndex.Position]]): Set[TileIndex.Position] =
    tiles.getOrElse(TileIndex.Layer(plane = 0, TileKey.nativeZoom), Set.empty)
}
