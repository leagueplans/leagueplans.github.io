package com.leagueplans.scraper.wiki.decoder.shops

import com.leagueplans.scraper.wiki.decoder.shops.ShopTradeDecoder.given
import com.leagueplans.scraper.wiki.model.ShopTrade
import io.circe.Json
import org.scalatest.EitherValues
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class ShopTradeDecoderTest extends AnyFreeSpec with Matchers with EitherValues {
  "ShopTradeDecoder" - {
    "decoding a row" in {
      Json.obj(
        "page_name" -> Json.fromString("Log basket"),
        "uses_facility" -> Json.arr(Json.fromString("Forestry Shop")),
        "production_json" -> Json.fromString(
          """{"ticks":"1","materials":[{"quantity":"5,000","name":"Anima-infused bark"},{"quantity":"1-3","name":"Oak logs"},{"quantity":2,"name":"Rope"}],"output":{"cost":0,"quantity":"1","name":"Log basket"}}"""
        )
      ).as[ShopTrade].value shouldBe
        ShopTrade(List("Forestry Shop"), "Log basket", Some(1), List("Anima-infused bark" -> Some(5000), "Oak logs" -> None, "Rope" -> Some(2)))
    }

    "decoding a row without a facility, a name, or materials" in {
      Json.obj(
        "page_name" -> Json.fromString("Air rune"),
        "production_json" -> Json.fromString("""{"output":""}""")
      ).as[ShopTrade].value shouldBe ShopTrade(List.empty, "Air rune", None, List.empty)
    }
  }
}
