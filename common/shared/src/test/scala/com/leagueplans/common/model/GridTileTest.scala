package com.leagueplans.common.model

import com.leagueplans.common.JsonSpec
import io.circe.Json

final class GridTileTest extends JsonSpec {
  "GridTile" - {
    "encoding values to and decoding values from an expected encoding" in
      testRoundTripSerialisation(
        GridTile(1, "Complete a quest", row = 2, column = 3),
        Json.obj(
          "id" -> Json.fromInt(1),
          "description" -> Json.fromString("Complete a quest"),
          "row" -> Json.fromInt(2),
          "column" -> Json.fromInt(3)
        )
      )
  }
}
