package com.leagueplans.scraper.maps

import com.leagueplans.common.model.GameMap
import com.leagueplans.common.model.GameMap.{Piece, Point}
import com.leagueplans.scraper.wiki.model.MapPin
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class MapSheetsTest extends AnyFreeSpec with Matchers {
  private def map(id: Int, surface: Boolean, squares: Piece*): GameMap =
    GameMap(id, s"Map $id", surface, Point(id, 0, 0, 0), squares.toList, zones = List.empty)

  private val sheets =
    MapSheets(List(
      map(0, surface = true, Piece(3200, 3200, 0, 4, 3200, 3200)),
      map(26, surface = false, Piece(2496, 4672, 0, 1, 3072, 10304), Piece(2880, 5312, 2, 1, 2880, 5312))
    ))

  private def pin(x: Int, y: Int, mapID: Option[Int], plane: Int = 0): MapPin =
    MapPin(x, y, plane, zoom = Some(2), mapID)

  "MapSheets" - {
    "finds where in the world a point on a sheet is" in {
      sheets.toWorld(pin(3084, 10336, mapID = Some(26))) shouldBe Some(pin(2508, 4704, mapID = None))
    }

    "finds the level that a sheet's ground floor is on" in {
      sheets.toWorld(pin(2890, 5320, mapID = Some(26))) shouldBe Some(pin(2890, 5320, mapID = None, plane = 2))
    }

    "finds nothing where the sheet is empty" in {
      sheets.toWorld(pin(3222, 3218, mapID = Some(26))) shouldBe None
    }

    "keeps a point that isn't on a sheet" in {
      // The surface, the wiki's map of everything, and one of its own
      List(None, Some(0), Some(-1), Some(10161)).foreach { mapID =>
        val point = pin(2321, 9805, mapID)
        sheets.toWorld(point) shouldBe Some(point)
      }
    }
  }
}
