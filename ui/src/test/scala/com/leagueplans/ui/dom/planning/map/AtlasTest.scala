package com.leagueplans.ui.dom.planning.map

import com.leagueplans.common.model.GameMap.{Link, Point}
import com.leagueplans.common.model.{GameMap, GameMaps}
import com.leagueplans.ui.dom.planning.map.Camera.Area
import com.leagueplans.ui.dom.planning.map.TestAtlas.{atlas, cellar, surface}
import com.leagueplans.ui.model.plan.WorldPoint
import io.circe.Json
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class AtlasTest extends AnyFreeSpec with Matchers {
  "Atlas" - {
    "project" - {
      "puts a point on the map that shows it, where it shows it" in {
        atlas.project(WorldPoint(3210, 9610, 1)) shouldBe (cellar, WorldPoint(3210, 3210, 1))
        atlas.project(WorldPoint(3210, 3210, 2)) shouldBe (surface, WorldPoint(3210, 3210, 2))
      }

      "puts a point on no map elsewhere, where it is" in {
        atlas.project(WorldPoint(3210, 9700, 0)) shouldBe (Atlas.elsewhere, WorldPoint(3210, 9700, 0))
        Atlas.empty.project(WorldPoint(3210, 3210, 0)) shouldBe (Atlas.elsewhere, WorldPoint(3210, 3210, 0))
      }
    }

    "unproject" - {
      "finds where in the world a point on a map is" in {
        atlas.unproject(cellar, WorldPoint(3210, 3210, 1)) shouldBe Some(WorldPoint(3210, 9610, 1))
        atlas.unproject(Atlas.elsewhere, WorldPoint(1, 2, 3)) shouldBe Some(WorldPoint(1, 2, 3))
      }

      "finds nothing where a map shows nothing" in {
        atlas.unproject(cellar, WorldPoint(3000, 3000, 0)) shouldBe None
      }
    }

    "views are the surface, the rest by name, then elsewhere, or none without maps" in {
      atlas.views shouldBe List(surface, cellar, Atlas.elsewhere)
      Atlas.empty.views shouldBe List.empty

      val named = List(5 -> "Zanaris", 6 -> "Abyss").map((id, name) =>
        GameMap(id, name, surface = false, Point(id, 0, 0, 0), List.empty, List.empty)
      )
      Atlas(GameMaps(named ++ atlas.maps.maps, List.empty)).views shouldBe List(surface, 6, cellar, 5, Atlas.elsewhere)
    }

    "names elsewhere, and counts the surface's and elsewhere's floors as the world's" in {
      atlas.name(Atlas.elsewhere) shouldBe "Elsewhere"
      atlas.floors(cellar) shouldBe 2
      atlas.floors(surface) shouldBe 4
      atlas.floors(Atlas.elsewhere) shouldBe 4
    }

    "has maps only when it's read some" in {
      atlas.hasMaps shouldBe true
      Atlas.empty.hasMaps shouldBe false
    }

    "bounds what a map shows, and nothing for elsewhere" in {
      atlas.extent(cellar) shouldBe Some(Area(west = 3200, south = 3200, east = 3264, north = 3264))
      atlas.extent(Atlas.elsewhere) shouldBe None
    }

    "finds the links from a map" in {
      atlas.linksFrom(surface) shouldBe List(Link(Point(surface, 3205, 3205, 0), Point(cellar, 3205, 3205, 0)))
      atlas.linksFrom(cellar) shouldBe List.empty
    }

    "reads no maps from a file it can't read" in {
      Atlas.read(Json.fromString("nonsense")).map(_.views) shouldBe None
    }
  }
}
