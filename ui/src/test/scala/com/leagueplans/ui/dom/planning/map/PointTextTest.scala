package com.leagueplans.ui.dom.planning.map

import com.leagueplans.ui.model.plan.WorldPoint
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class PointTextTest extends AnyFreeSpec with Matchers {
  "PointText" - {
    "is the coordinates alone on the surface's ground floor" in {
      PointText(WorldPoint(3222, 3218, plane = 0), Atlas.empty) shouldBe "3222, 3218"
      PointText(WorldPoint(3210, 3210, plane = 0), TestAtlas.atlas) shouldBe "3210, 3210"
    }

    "says which floor, above the ground" in {
      PointText(WorldPoint(3222, 3218, plane = 2), Atlas.empty) shouldBe "3222, 3218, floor 2"
    }

    "names the map, and counts the floor as it does" in {
      PointText(WorldPoint(3210, 9610, plane = 0), TestAtlas.atlas) shouldBe "3210, 9610, Cellar"
      PointText(WorldPoint(3210, 9610, plane = 1), TestAtlas.atlas) shouldBe "3210, 9610, floor 1, Cellar"
    }

    "says it's underground off the surface's side of the world, on no map" in {
      PointText(WorldPoint(3232, 9866, plane = 0), Atlas.empty) shouldBe "3232, 9866, underground"
      PointText(WorldPoint(3232, 9866, plane = 1), TestAtlas.atlas) shouldBe "3232, 9866, floor 1, underground"
    }
  }
}
