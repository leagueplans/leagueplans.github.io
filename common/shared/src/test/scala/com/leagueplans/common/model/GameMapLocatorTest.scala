package com.leagueplans.common.model

import com.leagueplans.common.model.GameMap.{Piece, Point}
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class GameMapLocatorTest extends AnyFreeSpec with Matchers {
  "GameMapLocator" - {
    val surface = map(0, squares = List(Piece(3200, 3200, 0, 4, 3200, 3200)))
    // A dungeon stored on level 2 and shown as its ground floor, a square moved and a zone moved
    val dungeon = map(
      7,
      squares = List(Piece(2880, 5312, 2, 1, 2880, 5312), Piece(3200, 9600, 0, 2, 1600, 1600)),
      zones = List(Piece(3208, 9608, 0, 1, 1000, 1000))
    )
    val locator = GameMapLocator(List(surface, dungeon))

    "locate" - {
      "keeps a point on a map that shows the world as it is" in {
        locator.locate(3222, 3218, 1) shouldBe Some(Point(0, 3222, 3218, 1))
      }

      "moves a point to where its square is shown" in {
        locator.locate(3201, 9603, 1) shouldBe Some(Point(7, 1601, 1603, 1))
      }

      "shows a square's lowest level as the map's ground floor" in {
        locator.locate(2890, 5320, 2) shouldBe Some(Point(7, 2890, 5320, 0))
      }

      "prefers a zone to the square around it" in {
        locator.locate(3210, 9615, 0) shouldBe Some(Point(7, 1002, 1007, 0))
      }

      "finds nothing outside the levels a piece shows" in {
        locator.locate(2890, 5320, 0) shouldBe None
        locator.locate(3210, 9615, 1) shouldBe Some(Point(7, 1610, 1615, 1))
      }

      "finds nothing on no map" in {
        locator.locate(1000, 1000, 0) shouldBe None
      }
    }

    "unlocate" - {
      "is where in the world a point on a map is" in {
        locator.unlocate(Point(7, 1601, 1603, 1)) shouldBe Some((3201, 9603, 1))
        locator.unlocate(Point(7, 2890, 5320, 0)) shouldBe Some((2890, 5320, 2))
        locator.unlocate(Point(7, 1002, 1007, 0)) shouldBe Some((3210, 9615, 0))
      }

      "prefers a zone to the square around it" in {
        val zoneInSquare = map(8, squares = List(Piece(3200, 9600, 0, 1, 640, 640)), zones = List(Piece(4000, 4000, 0, 1, 648, 648)))
        GameMapLocator(List(zoneInSquare)).unlocate(Point(8, 650, 651, 0)) shouldBe Some((4002, 4003, 0))
      }

      "finds nothing where a map shows nothing" in {
        locator.unlocate(Point(7, 5000, 5000, 0)) shouldBe None
        locator.unlocate(Point(7, 2890, 5320, 1)) shouldBe None
      }

      "undoes locate" in {
        List((3222, 3218, 3), (3201, 9603, 1), (2890, 5320, 2), (3210, 9615, 0)).foreach { (x, y, plane) =>
          locator.locate(x, y, plane).flatMap(locator.unlocate) shouldBe Some((x, y, plane))
        }
      }
    }
  }

  private def map(id: Int, squares: List[Piece], zones: List[Piece] = List.empty): GameMap =
    GameMap(id, s"Map $id", surface = id == 0, Point(id, 0, 0, 0), squares, zones)
}
