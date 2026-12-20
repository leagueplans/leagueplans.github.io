package com.leagueplans.common.model

import com.leagueplans.common.JsonSpec
import io.circe.Json
import org.scalatest.Assertion

/** Item's JSON encodings. ItemTest covers its binary ones, whose spec can't share these helpers */
final class ItemJsonTest extends JsonSpec {
  "Item" - {
    "Image" - {
      "Bin" - {
        "encoding values to and decoding values from an expected encoding" in
          testRoundTripSerialisation(Item.Image.Bin(25), Json.fromInt(25))
      }
    }

    "Bankable" - {
      "encoding values to and decoding values from an expected encoding" - {
        def test(bankable: Item.Bankable, expectedJson: Json): Assertion =
          testRoundTripSerialisation(bankable, expectedJson)

        "Yes, stacking" in test(Item.Bankable.Yes(stacks = true), Json.obj("Yes" -> Json.True))
        "Yes, not stacking" in test(Item.Bankable.Yes(stacks = false), Json.obj("Yes" -> Json.False))
        "No" in test(Item.Bankable.No, Json.obj("No" -> Json.obj()))
      }

      "refuses an unknown case" in {
        Json.obj("Maybe" -> Json.True).as[Item.Bankable].isLeft shouldBe true
      }
    }
  }
}
