package com.leagueplans.common.model

import cats.data.NonEmptyList
import com.leagueplans.common.JsonSpec
import com.leagueplans.common.model.ShopLine.{Cost, Offer, Pricing}
import io.circe.Json
import io.circe.syntax.EncoderOps
import org.scalatest.Assertion

final class ShopLineTest extends JsonSpec {
  private val coins: ShopCurrency = ShopCurrency.OfItem(Item.ID(1))
  private val rising: Pricing = Pricing.Rising(coins, value = 6, markup = 1300, rise = 30)

  "ShopLine" - {
    "encoding values to and decoding values from an expected encoding" - {
      def test(line: ShopLine, expectedJson: Json): Assertion =
        testRoundTripSerialisation(line, expectedJson)

      "with every field" in
        test(
          ShopLine(
            Item.ID(2),
            rising,
            stock = Some(5),
            restockTicks = Some(100),
            modes = Set(ShopMode.DemonicPactsLeague),
            label = Some("With Barbarian Training")
          ),
          Json.obj(
            "item" -> Item.ID(2).asJson,
            "pricing" -> rising.asJson,
            "stock" -> Json.fromInt(5),
            "restockTicks" -> Json.fromInt(100),
            "modes" -> Json.arr(ShopMode.DemonicPactsLeague.asJson),
            "label" -> Json.fromString("With Barbarian Training")
          )
        )

      "without the optional ones" in
        test(
          ShopLine(Item.ID(2), rising, stock = None, restockTicks = None, modes = Set.empty, label = None),
          Json.obj(
            "item" -> Item.ID(2).asJson,
            "pricing" -> rising.asJson,
            "stock" -> Json.Null,
            "restockTicks" -> Json.Null,
            "modes" -> Json.arr(),
            "label" -> Json.Null
          )
        )
    }

    "Pricing" - {
      "encoding values to and decoding values from an expected encoding" - {
        def test(pricing: Pricing, expectedJson: Json): Assertion =
          testRoundTripSerialisation(pricing, expectedJson)

        "Fixed" in {
          val offer = Offer(250, List(Cost(coins, 35)))
          test(
            Pricing.Fixed(NonEmptyList.one(offer)),
            Json.obj("Fixed" -> Json.obj("offers" -> Json.arr(offer.asJson)))
          )
        }

        "Rising" in
          test(
            rising,
            Json.obj("Rising" -> Json.obj(
              "currency" -> coins.asJson,
              "value" -> Json.fromInt(6),
              "markup" -> Json.fromInt(1300),
              "rise" -> Json.fromInt(30)
            ))
          )
      }
    }

    "Offer" - {
      "encoding values to and decoding values from an expected encoding" in {
        val cost = Cost(coins, 35)
        testRoundTripSerialisation(
          Offer(250, List(cost)),
          Json.obj("size" -> Json.fromInt(250), "price" -> Json.arr(cost.asJson))
        )
      }
    }

    "Cost" - {
      "encoding values to and decoding values from an expected encoding" in
        testRoundTripSerialisation(
          Cost(coins, 35),
          Json.obj("currency" -> coins.asJson, "amount" -> Json.fromInt(35))
        )
    }
  }
}
