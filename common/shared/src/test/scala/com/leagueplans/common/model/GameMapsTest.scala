package com.leagueplans.common.model

import com.leagueplans.common.JsonSpec
import io.circe.Json
import io.circe.syntax.EncoderOps

final class GameMapsTest extends JsonSpec {
  "GameMaps" - {
    "encoding values to and decoding values from an expected encoding" in {
      val point = GameMap.Point(0, 3222, 3218, 0)
      val map = GameMap(0, "Gielinor Surface", surface = true, point, List.empty, List.empty)
      val link = GameMap.Link(point, point)
      testRoundTripSerialisation(
        GameMaps(List(map), List(link)),
        Json.obj("maps" -> Json.arr(map.asJson), "links" -> Json.arr(link.asJson))
      )
    }

    "directory" - {
      "is under maps, by the map's id" in {
        GameMaps.directory(12) shouldBe "maps/12"
      }

      "is unmapped for what none of the maps show" in {
        GameMaps.directory(GameMaps.elsewhere) shouldBe "unmapped"
      }
    }
  }
}
