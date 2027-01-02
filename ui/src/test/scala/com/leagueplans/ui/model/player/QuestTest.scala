package com.leagueplans.ui.model.player

import com.leagueplans.common.JsonSpec
import io.circe.Json

final class QuestTest extends JsonSpec {
  "Quest" - {
    "encoding values to and decoding values from an expected encoding" in
      testRoundTripSerialisation(
        Quest(24, "Dragon Slayer I", points = 2),
        Json.obj(
          "id" -> Json.fromInt(24),
          "name" -> Json.fromString("Dragon Slayer I"),
          "points" -> Json.fromInt(2)
        )
      )
  }
}
