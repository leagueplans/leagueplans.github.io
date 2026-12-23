package com.leagueplans.common.model

import cats.data.NonEmptyList
import com.leagueplans.common.JsonSpec
import io.circe.Json
import io.circe.syntax.EncoderOps
import org.scalatest.Assertion

final class RetiredItemTest extends JsonSpec {
  private val spade =
    Item(
      Item.ID(9),
      gameID = Some(952),
      name = "Spade",
      examine = "A slightly muddy spade.",
      NonEmptyList.one((Item.Image.Bin(1), Item.Image.Path("9/1.png"))),
      Item.Bankable.Yes(stacks = true),
      stackable = false,
      noteable = true,
      equipmentType = None,
      infobox = InfoboxKey(1, List.empty)
    )

  "RetiredItem" - {
    "encoding values to and decoding values from an expected encoding" - {
      def test(retired: RetiredItem, expectedJson: Json): Assertion =
        testRoundTripSerialisation(retired, expectedJson)

      "MergedInto" in
        test(
          RetiredItem.MergedInto(Item.ID(8), into = Item.ID(7)),
          Json.obj("MergedInto" -> Json.obj("id" -> Item.ID(8).asJson, "into" -> Item.ID(7).asJson))
        )

      "Gone" in
        test(
          RetiredItem.Gone(spade),
          Json.obj("Gone" -> Json.obj("item" -> spade.asJson))
        )
    }
  }
}
