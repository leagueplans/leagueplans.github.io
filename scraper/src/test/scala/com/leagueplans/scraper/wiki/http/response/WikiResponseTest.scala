package com.leagueplans.scraper.wiki.http.response

import io.circe.parser.decode
import org.scalatest.EitherValues
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class WikiResponseTest extends AnyFreeSpec with Matchers with EitherValues {
  private def decodeTitles(json: String): WikiResponse.Success[TitlePage] =
    decode[WikiResponse[TitlePage]](json)(using WikiResponse.decoder(using summon[io.circe.Decoder[TitlePage]])).value match {
      case success: WikiResponse.Success[TitlePage] => success
      case failure: WikiResponse.Failure => fail(s"Decoded as a failure: $failure")
    }

  "WikiResponse" - {
    "decoding where titles lead" - {
      val response = decodeTitles(
        """{
          |  "batchcomplete": true,
          |  "query": {
          |    "normalized": [{ "fromencoded": false, "from": "prayer potion(3)", "to": "Prayer potion(3)" }],
          |    "redirects": [
          |      { "from": "Prayer potion(3)", "to": "Prayer potion", "tofragment": "3 dose" },
          |      { "from": "Gp", "to": "Coins" }
          |    ],
          |    "pages": [
          |      { "pageid": 1, "ns": 0, "title": "Prayer potion" },
          |      { "pageid": 2, "ns": 0, "title": "Coins" },
          |      { "ns": 0, "title": "No such page", "missing": true }
          |    ]
          |  }
          |}""".stripMargin
      )

      "keeps the section that a redirect points to" in {
        response.redirectFragments shouldBe Map("Prayer potion(3)" -> "3 dose")
      }

      "follows a title to the page's own" in {
        response.resolve("prayer potion(3)") shouldBe "Prayer potion"
        response.resolve("Gp") shouldBe "Coins"
      }

      "keeps a title that has no page" in {
        response.pages shouldBe List(
          TitlePage("Prayer potion", Some(1)),
          TitlePage("Coins", Some(2)),
          TitlePage("No such page", None)
        )
      }
    }
  }
}
