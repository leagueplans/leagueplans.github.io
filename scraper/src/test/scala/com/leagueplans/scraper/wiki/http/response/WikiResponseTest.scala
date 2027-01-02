package com.leagueplans.scraper.wiki.http.response

import io.circe.{Decoder, parser}
import org.scalatest.EitherValues
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers
import zio.http.QueryParams

final class WikiResponseTest extends AnyFreeSpec with Matchers with EitherValues {
  private def decode(json: String): Either[io.circe.Error, WikiResponse[String]] =
    parser.decode[WikiResponse[String]](json)(using
      WikiResponse.decoder(using WikiResponse.existingPage.map((page, _) => page.name.wikiName))
    )

  private def decodeTitles(json: String): WikiResponse.Success[TitlePage] =
    parser.decode[WikiResponse[TitlePage]](json)(using WikiResponse.decoder(using summon[Decoder[TitlePage]])).value match {
      case success: WikiResponse.Success[TitlePage] => success
      case failure: WikiResponse.Failure => fail(s"Decoded as a failure: $failure")
    }

  "WikiResponse" - {
    "decodes the pages found, how to ask for more, and how the titles asked for were resolved" in {
      decode(
        """{
          |  "continue": { "gcmcontinue": "page|1", "continue": "gcmcontinue||" },
          |  "query": {
          |    "normalized": [{ "from": "logs_a", "to": "Logs a" }],
          |    "redirects": [{ "from": "Logs a", "to": "Logs" }],
          |    "pages": [{ "pageid": 1, "ns": 0, "title": "Logs" }]
          |  }
          |}""".stripMargin
      ).value shouldBe WikiResponse.Success(
        Some(QueryParams("gcmcontinue" -> "page|1", "continue" -> "gcmcontinue||")),
        warnings = Map.empty,
        normalised = Map("logs_a" -> "Logs a"),
        redirects = Map("Logs a" -> "Logs"),
        redirectFragments = Map.empty,
        List("Logs")
      )
    }

    "decodes an empty category, for which the wiki leaves out the results, as no pages" in {
      decode("""{ "batchcomplete": true }""").value shouldBe
        WikiResponse.Success(None, Map.empty, Map.empty, Map.empty, Map.empty, List.empty)
    }

    "refuses a response with neither results nor the end of the query" in {
      decode("{}").isLeft shouldBe true
    }

    "decodes an error" in {
      decode("""{ "error": { "code": "badvalue", "info": "Unrecognised value" } }""").value should matchPattern {
        case WikiResponse.Failure(_) =>
      }
    }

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
