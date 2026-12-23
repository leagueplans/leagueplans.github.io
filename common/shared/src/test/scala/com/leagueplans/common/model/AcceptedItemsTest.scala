package com.leagueplans.common.model

import cats.data.NonEmptyList
import com.leagueplans.common.JsonSpec
import com.leagueplans.common.model.AcceptedItems.Retirement
import io.circe.Json
import io.circe.syntax.EncoderOps
import org.scalatest.Assertion

final class AcceptedItemsTest extends JsonSpec {
  private def key(pageID: Int): InfoboxKey = InfoboxKey(pageID, List.empty)

  private def data(name: String): ItemData =
    ItemData(
      gameID = None,
      name,
      examine = "",
      NonEmptyList.one(ItemData.Image(Item.Image.Bin(1), "png", "0f1e2d3c4b5a6978", "sha1")),
      Item.Bankable.Yes(stacks = true),
      stackable = false,
      noteable = false,
      equipmentType = None
    )

  "AcceptedItems" - {
    "Retirement" - {
      "encoding values to and decoding values from an expected encoding" - {
        def test(retirement: Retirement, expectedJson: Json): Assertion =
          testRoundTripSerialisation(retirement, expectedJson)

        "MergedInto" in
          test(
            Retirement.MergedInto(Item.ID(7)),
            Json.obj("MergedInto" -> Json.obj("item" -> Item.ID(7).asJson))
          )

        "Gone" in
          test(
            Retirement.Gone(key(4), data("Spade")),
            Json.obj("Gone" -> Json.obj("infobox" -> key(4).asJson, "data" -> data("Spade").asJson))
          )
      }
    }

    "encoding values to and decoding values from an expected encoding" in {
      val retirement: Retirement = Retirement.MergedInto(Item.ID(7))

      testRoundTripSerialisation(
        AcceptedItems(
          nextID = 12,
          Vector((key(1), Item.ID(7), data("Spade"))),
          retired = Map(Item.ID(8) -> retirement)
        ),
        Json.obj(
          "nextID" -> Json.fromInt(12),
          "items" -> Json.arr(Json.arr(key(1).asJson, Item.ID(7).asJson, data("Spade").asJson)),
          "retired" -> Json.arr(Json.arr(Item.ID(8).asJson, retirement.asJson))
        )
      )
    }

    // Keeps a scrape that changes nothing from producing a diff
    "encoding" - {
      "orders items by key regardless of the order they were given in" in {
        val accepted =
          AcceptedItems(
            nextID = 3,
            Vector((key(3), Item.ID(2), data("C")), (key(1), Item.ID(0), data("A")), (key(2), Item.ID(1), data("B"))),
            retired = Map.empty
          )

        accepted.asJson.as[AcceptedItems].value.items.map(_._1) shouldBe Vector(key(1), key(2), key(3))
      }

      "orders retired items by ID regardless of the order they were given in" in {
        val accepted =
          AcceptedItems(
            nextID = 10,
            items = Vector.empty,
            retired = List(9, 7, 8).map(id => Item.ID(id) -> Retirement.MergedInto(Item.ID(1))).toMap
          )

        accepted.asJson.hcursor.get[Vector[(Item.ID, Retirement)]]("retired").value.map(_._1) shouldBe
          Vector(Item.ID(7), Item.ID(8), Item.ID(9))
      }
    }

    "splits into each item's data and ID" in {
      val accepted = AcceptedItems(nextID = 12, Vector((key(1), Item.ID(0), data("A")), (key(2), Item.ID(7), data("B"))), Map.empty)

      accepted.data shouldBe Vector(key(1) -> data("A"), key(2) -> data("B"))
      accepted.ids shouldBe Map(key(1) -> Item.ID(0), key(2) -> Item.ID(7))
    }
  }
}
