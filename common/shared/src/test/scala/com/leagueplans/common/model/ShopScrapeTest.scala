package com.leagueplans.common.model

import com.leagueplans.common.JsonSpec
import io.circe.Json
import io.circe.syntax.EncoderOps

final class ShopScrapeTest extends JsonSpec {
  "ShopScrape" - {
    "encoding values to and decoding values from an expected encoding" in {
      val shop = ScrapedShop(40, "Store", None, List.empty, List.empty, 0, Vector.empty)
      val finding = ShopScrape.Finding("Places without a region", List("Yanille"))
      testRoundTripSerialisation(
        ShopScrape(Vector(shop), List(finding)),
        Json.obj("shops" -> Json.arr(shop.asJson), "findings" -> Json.arr(finding.asJson))
      )
    }

    "Finding" - {
      "encoding values to and decoding values from an expected encoding" in
        testRoundTripSerialisation(
          ShopScrape.Finding("Places without a region", List("Yanille")),
          Json.obj(
            "title" -> Json.fromString("Places without a region"),
            "entries" -> Json.arr(Json.fromString("Yanille"))
          )
        )
    }
  }
}
