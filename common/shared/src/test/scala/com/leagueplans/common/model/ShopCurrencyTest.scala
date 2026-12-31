package com.leagueplans.common.model

import com.leagueplans.common.JsonSpec
import io.circe.Json
import io.circe.syntax.EncoderOps
import org.scalatest.Assertion

final class ShopCurrencyTest extends JsonSpec {
  "ShopCurrency" - {
    "encoding values to and decoding values from an expected encoding" - {
      def test(currency: ShopCurrency, expectedJson: Json): Assertion =
        testRoundTripSerialisation(currency, expectedJson)

      "OfItem" in
        test(ShopCurrency.OfItem(Item.ID(7)), Json.obj("OfItem" -> Json.obj("item" -> Item.ID(7).asJson)))

      "Points" in
        test(
          ShopCurrency.Points("Slayer points"),
          Json.obj("Points" -> Json.obj("name" -> Json.fromString("Slayer points")))
        )
    }
  }
}
