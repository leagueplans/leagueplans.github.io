package com.leagueplans.scraper.main.runner

import com.leagueplans.common.model.{Place, PlaceScrape}
import com.leagueplans.scraper.wiki.model.PageDescriptor
import com.leagueplans.scraper.wiki.streaming.PageStream
import io.circe.Json
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers
import org.scalatest.{EitherValues, TryValues}
import zio.Chunk
import zio.http.{Request, URL}

final class ScrapeWikiPlacesRunnerTest extends AnyFreeSpec with Matchers with EitherValues with TryValues {
  private def place(name: String, x: Int): Place = Place(name, x, y = 3200, plane = 0, Place.Kind.Local)

  private def unreadable(name: String): PageStream.Error = {
    val id = Json.fromInt(1).as[PageDescriptor.ID].value
    (PageDescriptor(id, PageDescriptor.Name.from(name)), RuntimeException("Unexpected format"))
  }

  "ScrapeWikiPlacesRunner" - {
    "sorts the places, and keeps one of each" in {
      val places = Chunk(place("Varrock", 2), place("Lumbridge", 3), place("Varrock", 1), place("Varrock", 2))
      ScrapeWikiPlacesRunner.collect(Chunk.empty, places).success.value shouldBe
        PlaceScrape(Vector(place("Lumbridge", 3), place("Varrock", 1), place("Varrock", 2)), List.empty)
    }

    "names the pages that couldn't be read, once each" in {
      val errors = Chunk(unreadable("Yanille"), unreadable("Falador"), unreadable("Yanille"))
      ScrapeWikiPlacesRunner.collect(errors, Chunk(place("Varrock", 1))).success.value shouldBe
        PlaceScrape(Vector(place("Varrock", 1)), List("Falador", "Yanille"))
    }

    "fails if a request did, as its pages' places would be missing" in {
      val request = Request.get(URL.decode("https://oldschool.runescape.wiki/api.php").value)
      val errors = Chunk[PageStream.Error](unreadable("Yanille"), (request, RuntimeException("Timed out")))
      ScrapeWikiPlacesRunner.collect(errors, Chunk(place("Varrock", 1))).failure.exception should
        have message "Requests that failed: 1. The first was to https://oldschool.runescape.wiki/api.php"
    }
  }
}
