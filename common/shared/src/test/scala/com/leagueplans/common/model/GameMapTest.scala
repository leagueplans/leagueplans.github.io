package com.leagueplans.common.model

import com.leagueplans.common.JsonSpec
import io.circe.Json
import io.circe.syntax.EncoderOps

final class GameMapTest extends JsonSpec {
  "GameMap" - {
    val map = GameMap(
      id = 7,
      name = "God Wars Dungeon",
      surface = false,
      start = GameMap.Point(7, 2880, 5312, 0),
      squares = List(GameMap.Piece(2880, 5312, 2, 1, 2880, 5312)),
      zones = List(GameMap.Piece(2904, 5200, 0, 1, 2840, 5300))
    )

    "encoding values to and decoding values from an expected encoding" in
      testRoundTripSerialisation(
        map,
        Json.obj(
          "id" -> Json.fromInt(7),
          "name" -> Json.fromString("God Wars Dungeon"),
          "surface" -> Json.False,
          "start" -> map.start.asJson,
          "squares" -> Json.arr(map.squares.map(_.asJson)*),
          "zones" -> Json.arr(map.zones.map(_.asJson)*)
        )
      )

    "floors" - {
      "is the most levels any of its pieces shows" in {
        map.copy(zones = List(GameMap.Piece(0, 0, 0, 3, 0, 0))).floors shouldBe 3
      }

      "is one for a map with no pieces" in {
        map.copy(squares = List.empty, zones = List.empty).floors shouldBe 1
      }
    }

    "Piece" - {
      "encoding values to and decoding values from an expected encoding" in
        testRoundTripSerialisation(
          GameMap.Piece(3200, 9600, 1, 2, 3264, 9664),
          Json.arr(List(3200, 9600, 1, 2, 3264, 9664).map(Json.fromInt)*)
        )

      "refuses a list of the wrong length" in {
        Json.arr(List(1, 2, 3).map(Json.fromInt)*).as[GameMap.Piece].isLeft shouldBe true
      }
    }

    "Point" - {
      "encoding values to and decoding values from an expected encoding" in
        testRoundTripSerialisation(
          GameMap.Point(12, 3200, 9600, 1),
          Json.obj("map" -> Json.fromInt(12), "x" -> Json.fromInt(3200), "y" -> Json.fromInt(9600), "plane" -> Json.fromInt(1))
        )
    }

    "Link" - {
      "encoding values to and decoding values from an expected encoding" in
        testRoundTripSerialisation(
          GameMap.Link(GameMap.Point(0, 3244, 3383, 0), GameMap.Point(12, 3244, 9783, 0)),
          Json.obj(
            "from" -> Json.obj("map" -> Json.fromInt(0), "x" -> Json.fromInt(3244), "y" -> Json.fromInt(3383), "plane" -> Json.fromInt(0)),
            "to" -> Json.obj("map" -> Json.fromInt(12), "x" -> Json.fromInt(3244), "y" -> Json.fromInt(9783), "plane" -> Json.fromInt(0))
          )
        )
    }
  }
}
