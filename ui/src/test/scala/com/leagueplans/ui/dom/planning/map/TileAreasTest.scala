package com.leagueplans.ui.dom.planning.map

import com.leagueplans.common.model.TileIndex.Position
import com.leagueplans.ui.dom.planning.map.Camera.Area
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class TileAreasTest extends AnyFreeSpec with Matchers {
  "TileAreas" - {
    "finds nothing among no tiles" in {
      TileAreas.largest(Set.empty) shouldBe None
    }

    "bounds a lone region" in {
      // Region (50, 50) is the tile at (50, -51)
      TileAreas.largest(Set(Position(50, -51))) shouldBe Some(Area(west = 3200, south = 3200, east = 3264, north = 3264))
    }

    "bounds the area with the most regions that share sides" in {
      val pair = Set(Position(0, -1), Position(1, -1))
      // Three regions, but touching only at their corners
      val diagonal = Set(Position(10, -11), Position(11, -12), Position(12, -13))
      TileAreas.largest(pair ++ diagonal) shouldBe Some(Area(west = 0, south = 0, east = 128, north = 64))
    }

    "finds the largest area wherever it is, and whichever way it runs" in {
      // One region furthest west, then five in a column, starting from its middle
      val lone = Position(0, -1)
      val column = (-15 to -11).map(Position(10, _))
      TileAreas.largest(Set(lone) ++ column) shouldBe Some(Area(west = 640, south = 640, east = 704, north = 960))
      // An L, whose corner is reached from the west
      val corner = Set(Position(20, -21), Position(21, -21), Position(21, -20), Position(21, -22))
      TileAreas.largest(Set(lone) ++ corner) shouldBe Some(Area(west = 1280, south = 1216, east = 1408, north = 1408))
    }

    "bounds the whole of an area, around any gaps in it" in {
      // A ring of regions (20, 20) to (22, 22), around (21, 21), which isn't a tile
      val ring = for (x <- 20 to 22; y <- -23 to -21 if !(x == 21 && y == -22)) yield Position(x, y)
      TileAreas.largest(ring.toSet) shouldBe Some(Area(west = 1280, south = 1280, east = 1472, north = 1472))
    }
  }
}
