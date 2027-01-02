package com.leagueplans.ui.dom.planning.map

import com.leagueplans.common.model.TileIndex
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class FloorsTest extends AnyFreeSpec with Matchers {
  "Floors" - {
    "drawn" - {
      def tiles(planes: Int*): PlaneTiles.Tiles =
        planes.map(plane => TileIndex.Layer(plane, 0) -> Set(TileIndex.Position(1, 1))).toMap

      "counts up to the highest floor with imagery, whatever's beneath it" in {
        Floors.drawn(tiles(0)) shouldBe 1
        Floors.drawn(tiles(0, 1, 3)) shouldBe 4
      }

      "leaves out a floor whose layer is empty" in {
        Floors.drawn(tiles(0) + (TileIndex.Layer(1, 0) -> Set.empty)) shouldBe 1
      }

      "is the ground when there's no imagery at all" in {
        Floors.drawn(Map.empty) shouldBe 1
      }
    }

    "offered" - {
      "is only the floors with imagery" in {
        Floors.offered(allowed = 6, drawn = Some(1), current = 0) shouldBe 1
      }

      "is all that the game's data allows until it's known which have imagery" in {
        Floors.offered(allowed = 6, drawn = None, current = 0) shouldBe 6
      }

      "includes the floor on show, as a step can be on one with no imagery" in {
        Floors.offered(allowed = 6, drawn = Some(1), current = 2) shouldBe 3
      }
    }
  }
}
