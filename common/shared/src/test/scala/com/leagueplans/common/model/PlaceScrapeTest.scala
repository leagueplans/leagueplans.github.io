package com.leagueplans.common.model

import com.leagueplans.common.JsonSpec
import io.circe.Json
import io.circe.syntax.EncoderOps

final class PlaceScrapeTest extends JsonSpec {
  "PlaceScrape" - {
    "encoding values to and decoding values from an expected encoding" in {
      val place = Place("Lumbridge", 3222, 3218, 0, Place.Kind.Town)
      testRoundTripSerialisation(
        PlaceScrape(Vector(place), List("Varrock")),
        Json.obj("places" -> Json.arr(place.asJson), "unreadablePages" -> Json.arr(Json.fromString("Varrock")))
      )
    }
  }
}
