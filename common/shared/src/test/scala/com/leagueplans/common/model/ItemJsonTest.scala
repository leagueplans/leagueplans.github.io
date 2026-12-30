package com.leagueplans.common.model

import cats.data.NonEmptyList
import com.leagueplans.common.JsonSpec
import io.circe.Json
import io.circe.syntax.EncoderOps
import org.scalatest.Assertion

/** Item's JSON encodings. ItemTest covers its binary ones, whose spec can't share these helpers */
final class ItemJsonTest extends JsonSpec {
  "Item" - {
    "ID" - {
      "encoding values to and decoding values from an expected encoding" in
        testRoundTripSerialisation(Item.ID(2352), Json.fromInt(2352))
    }

    "Image" - {
      "Bin" - {
        "encoding values to and decoding values from an expected encoding" in
          testRoundTripSerialisation(Item.Image.Bin(25), Json.fromInt(25))
      }

      "Path" - {
        "encoding values to and decoding values from an expected encoding" in
          testRoundTripSerialisation(Item.Image.Path("2352/25.png"), Json.fromString("2352/25.png"))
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

    "encoding values to and decoding values from an expected encoding" - {
      val (one, five) = (Item.Image.Bin(1), Item.Image.Bin(5))
      val (onePath, fivePath) = (Item.Image.Path("2352/1.png"), Item.Image.Path("2352/5.png"))

      def test(gameID: Option[Int], equipmentType: Option[EquipmentType], gameIDJson: Json, equipmentTypeJson: Json): Assertion = {
        val item =
          Item(
            Item.ID(2352),
            gameID,
            name = "Bronze arrow",
            examine = "Arrows with bronze heads.",
            NonEmptyList.of((one, onePath), (five, fivePath)),
            Item.Bankable.Yes(stacks = true),
            stackable = true,
            noteable = false,
            equipmentType,
            infobox = InfoboxKey(1234, List("Unpoisoned"))
          )

        testRoundTripSerialisation(
          item,
          Json.obj(
            "id" -> item.id.asJson,
            "gameID" -> gameIDJson,
            "name" -> Json.fromString("Bronze arrow"),
            "examine" -> Json.fromString("Arrows with bronze heads."),
            "images" -> Json.arr(Json.arr(one.asJson, onePath.asJson), Json.arr(five.asJson, fivePath.asJson)),
            "bankable" -> item.bankable.asJson,
            "stackable" -> Json.True,
            "noteable" -> Json.False,
            "equipmentType" -> equipmentTypeJson,
            "infobox" -> item.infobox.asJson
          )
        )
      }

      "with a game ID and an equipment type" in
        test(Some(882), Some(EquipmentType.Ammo), Json.fromInt(882), (EquipmentType.Ammo: EquipmentType).asJson)

      "without a game ID or an equipment type" in
        test(gameID = None, equipmentType = None, Json.Null, Json.Null)
    }
  }
}
