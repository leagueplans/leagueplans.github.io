package com.leagueplans.common.model

import cats.data.NonEmptyList
import com.leagueplans.common.JsonSpec
import io.circe.Json
import io.circe.syntax.EncoderOps

/** Shop's JSON encodings. ShopTest covers its binary ones, whose spec can't share these helpers */
final class ShopJsonTest extends JsonSpec {
  "Shop" - {
    "encoding values to and decoding values from an expected encoding" in {
      val location = Shop.Location("Lumbridge", Some("Misthalin"), Some(Shop.Point(3211, 3247, 0)))
      val line =
        ShopLine(
          Item.ID(2),
          ShopLine.Pricing.Fixed(NonEmptyList.one(ShopLine.Offer(1, List.empty))),
          stock = None,
          restockTicks = None,
          modes = Set.empty,
          label = None
        )

      testRoundTripSerialisation(
        Shop(
          Shop.ID(3),
          pageID = 40,
          name = "Lumbridge General Store",
          label = Some("Ring of Charos"),
          kinds = List("General stores"),
          locations = List(location),
          omittedTrades = 4,
          lines = Vector(line)
        ),
        Json.obj(
          "id" -> Json.fromInt(3),
          "pageID" -> Json.fromInt(40),
          "name" -> Json.fromString("Lumbridge General Store"),
          "label" -> Json.fromString("Ring of Charos"),
          "kinds" -> Json.arr(Json.fromString("General stores")),
          "locations" -> Json.arr(location.asJson),
          "omittedTrades" -> Json.fromInt(4),
          "lines" -> Json.arr(line.asJson)
        )
      )
    }

    "Location" - {
      "encoding values to and decoding values from an expected encoding" in {
        val point = Shop.Point(3211, 3247, 0)
        testRoundTripSerialisation(
          Shop.Location("Lumbridge", Some("Misthalin"), Some(point)),
          Json.obj(
            "name" -> Json.fromString("Lumbridge"),
            "region" -> Json.fromString("Misthalin"),
            "point" -> point.asJson
          )
        )
      }
    }

    "Point" - {
      "encoding values to and decoding values from an expected encoding" in
        testRoundTripSerialisation(
          Shop.Point(3211, 3247, 1),
          Json.obj("x" -> Json.fromInt(3211), "y" -> Json.fromInt(3247), "plane" -> Json.fromInt(1))
        )
    }
  }
}
