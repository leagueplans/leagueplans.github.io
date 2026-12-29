package com.leagueplans.common.model

import com.leagueplans.common.JsonSpec
import io.circe.Json
import io.circe.syntax.EncoderOps

final class ScrapedShopTest extends JsonSpec {
  private val location = Shop.Location("Lumbridge", Some("Misthalin"), point = None)
  private val scraped =
    ScrapedShop(40, "Lumbridge General Store", Some("east"), List("General stores"), List(location), 4, Vector.empty)

  "ScrapedShop" - {
    "encoding values to and decoding values from an expected encoding" in
      testRoundTripSerialisation(
        scraped,
        Json.obj(
          "pageID" -> Json.fromInt(40),
          "name" -> Json.fromString("Lumbridge General Store"),
          "label" -> Json.fromString("east"),
          "kinds" -> Json.arr(Json.fromString("General stores")),
          "locations" -> Json.arr(location.asJson),
          "omittedTrades" -> Json.fromInt(4),
          "lines" -> Json.arr()
        )
      )

    "becomes a shop with the ID it's given" in {
      scraped.toShop(Shop.ID(3)) shouldBe
        Shop(Shop.ID(3), 40, "Lumbridge General Store", Some("east"), List("General stores"), List(location), 4, Vector.empty)
    }
  }
}
