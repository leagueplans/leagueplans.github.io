package com.leagueplans.scraper.wiki.http.response

import com.leagueplans.scraper.wiki.model.PageDescriptor
import io.circe.parser
import org.scalatest.EitherValues
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers
import zio.http.QueryParams

final class WikiResponseTest extends AnyFreeSpec with Matchers with EitherValues {
  private def decode(json: String): Either[io.circe.Error, WikiResponse[String]] =
    parser.decode[WikiResponse[String]](json)(using
      WikiResponse.decoder(using WikiResponse.existingPage.map((page, _) => page.name.wikiName))
    )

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
        List("Logs")
      )
    }

    "decodes an empty category, for which the wiki leaves out the results, as no pages" in {
      decode("""{ "batchcomplete": true }""").value shouldBe
        WikiResponse.Success(None, Map.empty, Map.empty, Map.empty, List.empty)
    }

    "refuses a response with neither results nor the end of the query" in {
      decode("{}").isLeft shouldBe true
    }

    "decodes an error" in {
      decode("""{ "error": { "code": "badvalue", "info": "Unrecognised value" } }""").value should matchPattern {
        case WikiResponse.Failure(_) =>
      }
    }
  }
}
