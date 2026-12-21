package com.leagueplans.ui.dom.planning.map

import com.leagueplans.ui.dom.planning.map.Camera.{Area, Move, Size}
import com.leagueplans.ui.model.plan.WorldPoint
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class CameraTest extends AnyFreeSpec with Matchers {
  // Declared before the tests that use them, or -Wsafe-init warns
  /** 100 tiles square at 4 px per tile, so a 400 px map */
  private val view = Area(west = 3200, south = 3200, east = 3300, north = 3300)
  private val mapSize = Size(400, 400)

  "Camera" - {
    "stays put when the route is on show" in {
      Camera.follow(Vector(point(3250, 3250), point(3260, 3240)), view, pxPerTile = 4, mapSize) shouldBe Move.Stay
    }

    "stays put when there's nowhere to go" in {
      Camera.follow(Vector.empty, view, pxPerTile = 4, mapSize) shouldBe Move.Stay
    }

    "pans to a route near the view's edge, keeping the zoom" in {
      // Inside the view, but within its 8% margin
      Camera.follow(Vector(point(3203, 3250)), view, pxPerTile = 4, mapSize) shouldBe Move.Pan(3203.5, 3250.5)
    }

    "pans to the middle of a route that fits" in {
      Camera.follow(Vector(point(3400, 3400), point(3459, 3419)), view, pxPerTile = 4, mapSize) shouldBe Move.Pan(3430, 3410)
    }

    "finds the furthest zoom in that shows a whole area" in {
      // 100 tiles in 400 px is 4 px per tile, zoom 2
      Camera.fittingZoom(Area(0, 0, 100, 100), Size(400, 400), padding = 0) shouldBe 2
      // The padding leaves 360 px, 3.6 px per tile, so only zoom 1
      Camera.fittingZoom(Area(0, 0, 100, 100), Size(400, 400), padding = 20) shouldBe 1
      // The narrower side decides
      Camera.fittingZoom(Area(0, 0, 100, 25), Size(400, 200), padding = 0) shouldBe 2
      // A large area needs a zoom out past the tiles' own size
      Camera.fittingZoom(Area(0, 0, 3200, 3200), Size(400, 400), padding = 0) shouldBe -3
    }

    "zooms out to a route that wouldn't fit" in {
      // 81 tiles is 324 px, more than 80% of the map
      Camera.follow(Vector(point(3400, 3400), point(3480, 3400)), view, pxPerTile = 4, mapSize) shouldBe
        Move.Fit(Area(3400, 3400, 3481, 3401))
    }
  }

  private def point(x: Int, y: Int): WorldPoint =
    WorldPoint(x, y, plane = 0)
}
