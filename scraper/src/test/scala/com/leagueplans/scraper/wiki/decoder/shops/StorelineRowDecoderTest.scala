package com.leagueplans.scraper.wiki.decoder.shops

import com.leagueplans.scraper.wiki.decoder.shops.StorelineRowDecoder.given
import com.leagueplans.scraper.wiki.model.StorelineRow
import com.leagueplans.scraper.wiki.model.StorelineRow.Stock
import io.circe.Json
import org.scalatest.EitherValues
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class StorelineRowDecoderTest extends AnyFreeSpec with Matchers with EitherValues {
  // As the wiki's parser leaves a footnote
  private val footnote = "\u007f'\"`UNIQ--ref-0000016E-QINU`\"'\u007f"

  private def row(extra: Json = Json.obj(), fields: (String, String)*): Json =
    Json.fromFields(
      Map(
        "page_name" -> "Lumbridge General Store",
        "sold_item" -> "Knife",
        "store_sell_price" -> "7",
        "store_currency" -> "Coins",
        "store_sell_multiplier" -> "1300",
        "store_delta" -> "30",
        "store_stock" -> "5",
        "restock_time" -> "100",
        "store_notes" -> ""
      ).concat(fields).view.mapValues(Json.fromString).toMap + (
        "sold_item_json" -> Json.fromString(
          Json.obj(
            "Display name" -> Json.fromString("Knife"),
            "Location" -> Json.fromString("[[Lumbridge]]"),
            "LeagueRegion" -> Json.fromString("Misthalin")
          ).deepMerge(extra).noSpaces
        )
      )
    )

  private def decoded(json: Json): StorelineRow =
    json.as[StorelineRow].value

  "StorelineRowDecoder" - {
    "decoding a row" in {
      decoded(row()) shouldBe StorelineRow(
        page = "Lumbridge General Store",
        item = "Knife",
        displayName = "Knife",
        label = None,
        price = Some(7),
        currency = "Coins",
        markup = 1300,
        rise = 30,
        stock = Stock.Limited(5),
        restockTicks = Some(100),
        places = List(("[[Lumbridge]]", "Misthalin")),
        shopVersions = List.empty
      )
    }

    "rejects a rise that isn't a whole number of tenths of a percent" in {
      row(fields = "store_delta" -> "33.3").as[StorelineRow].isLeft shouldBe true
    }

    "takes a price of ten billion as not being for sale" in {
      decoded(row(fields = "store_sell_price" -> "10000000000")).price shouldBe None
    }

    "reads the stock" in {
      def stock(raw: String): Stock = decoded(row(fields = "store_stock" -> raw)).stock

      stock("0") shouldBe Stock.Limited(0)
      stock("∞") shouldBe Stock.Unlimited
      stock(s"∞$footnote") shouldBe Stock.Unlimited
      stock("N/A") shouldBe Stock.Unstated
      stock("") shouldBe Stock.Unstated
    }

    "leaves out a restock time that isn't known" in {
      decoded(row(fields = "restock_time" -> "-1")).restockTicks shouldBe None
      decoded(row(fields = "restock_time" -> "N/A")).restockTicks shouldBe None
    }

    "takes the brackets off a label" in {
      decoded(row(fields = "store_notes" -> "(Karamja gloves)")).label shouldBe Some("Karamja gloves")
      decoded(row(fields = "store_notes" -> "Demonic Pacts League")).label shouldBe Some("Demonic Pacts League")
    }

    "pairs several places with their regions" in {
      val extra = Json.obj(
        "Location" -> Json.arr(Json.fromString("[[Burthorpe]]"), Json.fromString("[[Edgeville]]")),
        "LeagueRegion" -> Json.arr(Json.fromString("Asgarnia"), Json.fromString("Misthalin"))
      )
      decoded(row(extra)).places shouldBe List(("[[Burthorpe]]", "Asgarnia"), ("[[Edgeville]]", "Misthalin"))
    }

    "reads which versions of the infobox sell the item" in {
      def shopVersions(json: Json): List[String] = decoded(row(Json.obj("Shop version" -> json))).shopVersions

      shopVersions(Json.fromString("(After quest)")) shouldBe List("(After quest)")
      shopVersions(Json.arr(Json.fromString("(1)"), Json.fromString("(2)"))) shouldBe List("(1)", "(2)")
    }

    "refuses a price that isn't a number" in {
      row(fields = "store_sell_price" -> "1-4").as[StorelineRow].isLeft shouldBe true
    }
  }
}
