package com.leagueplans.common.model

import com.leagueplans.common.JsonSpec
import com.leagueplans.common.model.ShopOverrides.{OnPage, PlaceRegion}
import io.circe.Json
import org.scalatest.Assertion

final class ShopOverridesTest extends JsonSpec {
  private val zanaris = PlaceRegion("Zanaris", "Elsewhere", why = "It's a world of its own")
  private val zanarisJson =
    Json.obj(
      "place" -> Json.fromString("Zanaris"),
      "region" -> Json.fromString("Elsewhere"),
      "why" -> Json.fromString("It's a world of its own")
    )

  private val store = OnPage("Store", why = "It misleads")
  private val storeJson = Json.obj("page" -> Json.fromString("Store"), "why" -> Json.fromString("It misleads"))

  "ShopOverrides" - {
    "encoding values to and decoding values from an expected encoding" in
      testRoundTripSerialisation(
        ShopOverrides(List(zanaris), List.empty),
        Json.obj("regions" -> Json.arr(zanarisJson), "shops" -> Json.arr())
      )

    "PlaceRegion" - {
      "encoding values to and decoding values from an expected encoding" in
        testRoundTripSerialisation(zanaris, zanarisJson)
    }

    "OnPage" - {
      "encoding values to and decoding values from an expected encoding" in
        testRoundTripSerialisation(
          store.copy(table = Some("East"), kinds = Some(List("Pubs")), items = Map("Cloak" -> List("Cloak 1", "Cloak 2"))),
          Json.obj(
            "page" -> Json.fromString("Store"),
            "table" -> Json.fromString("East"),
            "kinds" -> Json.arr(Json.fromString("Pubs")),
            "items" -> Json.obj("Cloak" -> Json.arr(Json.fromString("Cloak 1"), Json.fromString("Cloak 2"))),
            "why" -> Json.fromString("It misleads")
          )
        )

      "only needs a page and a reason" in {
        storeJson.as[OnPage].value shouldBe store
      }

      "refuses a field that it doesn't know" in {
        storeJson.deepMerge(Json.obj("kind" -> Json.arr())).as[OnPage].isLeft shouldBe true
      }

      "refuses an entry without a reason" in {
        Json.obj("page" -> Json.fromString("Store")).as[OnPage].isLeft shouldBe true
      }
    }

    "finds problems with" - {
      def test(regions: PlaceRegion*)(shops: OnPage*)(problems: String*): Assertion =
        ShopOverrides(regions.toList, shops.toList).problems shouldBe problems.toList

      "nothing in correct overrides" in
        test(zanaris)(store.copy(kinds = Some(List("Pubs"))), store.copy(table = Some("East"), kinds = Some(List.empty)))()

      "misspelt regions and kinds" in
        test(zanaris.copy(region = "Elsewere"))(store.copy(kinds = Some(List("Pubs", "Minning"))))(
          "Zanaris has an unknown region: Elsewere",
          "Store has an unknown kind: Minning"
        )

      "a table with items, which would change the whole page" in
        test()(store.copy(table = Some("East"), items = Map("Cloak" -> List.empty)))(
          "Store names a table, which can only have kinds"
        )

      "repeated entries" in
        test(zanaris, zanaris)(store, store)("Zanaris is listed more than once", "Store is listed more than once")

      "blank reasons" in
        test(zanaris.copy(why = " "))(store.copy(why = ""))("Zanaris doesn't say why", "Store doesn't say why")
    }
  }
}
