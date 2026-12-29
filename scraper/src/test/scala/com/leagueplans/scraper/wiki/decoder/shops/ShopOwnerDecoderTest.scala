package com.leagueplans.scraper.wiki.decoder.shops

import com.leagueplans.scraper.wiki.decoder.shops.ShopOwnerDecoder.given
import com.leagueplans.scraper.wiki.model.ShopOwner
import io.circe.Json
import org.scalatest.EitherValues
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class ShopOwnerDecoderTest extends AnyFreeSpec with Matchers with EitherValues {
  "ShopOwnerDecoder" - {
    "takes the pages that the owners link to" in {
      Json.obj(
        "page_name" -> Json.fromString("Slayer Rewards"),
        "owner" -> Json.fromString("[[Turael]], [[Smith (Varlamore)|Smith]]")
      ).as[ShopOwner].value shouldBe ShopOwner("Slayer Rewards", List("Turael", "Smith (Varlamore)"))
    }

    "decoding a shop without an owner" in {
      Json.obj("page_name" -> Json.fromString("Chest")).as[ShopOwner].value shouldBe ShopOwner("Chest", List.empty)
    }
  }
}
