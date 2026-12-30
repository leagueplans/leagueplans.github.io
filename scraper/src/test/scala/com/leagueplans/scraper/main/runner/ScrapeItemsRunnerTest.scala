package com.leagueplans.scraper.main.runner

import cats.data.NonEmptyList
import com.leagueplans.common.model.*
import com.leagueplans.gamecache.{CacheArchive, Definition, LocalArchive}
import com.leagueplans.scraper.dumper.items.ItemDumper
import com.leagueplans.scraper.http.HTTPClient
import com.leagueplans.scraper.main.CommandLineArgs
import com.leagueplans.scraper.reporter.RunResult
import com.leagueplans.scraper.wiki.http.WikiClient
import com.leagueplans.scraper.wiki.scraper.ItemsScraper
import io.circe.Json
import io.circe.parser.decode
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers
import zio.http.Header.UserAgent
import zio.http.URL
import zio.{Exit, Runtime, Schedule, Unsafe, ZIO}

import java.net.URI
import java.nio.file.{Files, Path}
import java.time.Duration
import java.util.Comparator
import scala.concurrent.duration.DurationInt
import scala.util.Using

final class ScrapeItemsRunnerTest extends AnyFreeSpec with Matchers {
  private val infobox = InfoboxKey(1, List.empty)
  private val accepted =
    ItemData(
      gameID = Some(1),
      name = "Pot",
      examine = "A pot.",
      images = NonEmptyList.one(ItemData.Image(Item.Image.Bin(1), "png", "hash", "sha1")),
      bankable = Item.Bankable.Yes(stacks = true),
      stackable = false,
      noteable = true,
      equipmentType = None
    )

  /** The wiki's answers: a page whose item has two game IDs, then the file of its icon */
  private val wiki = {
    def pages(page: (String, Json)*): Array[Byte] =
      Json.obj("query" -> Json.obj("pages" -> Json.arr(Json.obj(page*)))).noSpaces.getBytes

    val text =
      "{{Infobox Item\n|id = 1,2\n|image = [[File:Pot.png]]\n|examine = A pot.\n|stackable = No\n|noteable = Yes\n}}"
    val page = pages(
      "pageid" -> Json.fromInt(1),
      "title" -> Json.fromString("Pot"),
      "revisions" -> Json.arr(
        Json.obj("slots" -> Json.obj("main" -> Json.obj("content" -> Json.fromString(text))))
      )
    )
    val file = pages(
      "title" -> Json.fromString("File:Pot.png"),
      "imageinfo" -> Json.arr(Json.obj("sha1" -> Json.fromString("sha1")))
    )
    "api.php" -> List(200 -> page, 200 -> file)
  }

  private def scrape(address: URI, target: Path): Exit[Throwable, RunResult] = {
    val originalItems = Map(infobox -> accepted)
    val run =
      for {
        baseURL <- ZIO.fromEither(URL.decode(address.toString.stripSuffix("/")))
        httpClient <- HTTPClient.make("test", connectionPoolSize = 1, 5.seconds, maxRequestBurst = 10, 1.millisecond)
        userAgent = UserAgent(UserAgent.ProductOrComment.Product("test", version = None), List.empty)
        client = new WikiClient(httpClient, userAgent, baseURL, pageLimit = 50, Schedule.stop)
        scraper <- ZIO.fromTry(ItemsScraper.make(CommandLineArgs(Map("pages" -> "Pot")), client, originalItems))
        dumper <- ItemDumper.make(originalItems, target)
        result <- ScrapeItemsRunner(CacheArchive(address, Duration.ZERO), scraper, dumper).run
      } yield result

    Unsafe.unsafely(Runtime.default.unsafe.run(ZIO.scoped(run)))
  }

  private def withTarget[T](test: Path => T): T = {
    val target = Files.createTempDirectory("scrape")
    try test(target)
    finally Using.resource(Files.walk(target))(_.sorted(Comparator.reverseOrder()).forEach(Files.delete))
  }

  private def changesetIn(target: Path): Path =
    target.resolve("dump/data/changeset.json")

  "ScrapeItemsRunner" - {
    "fills in items from the game's data, and reports what it used" in withTarget { target =>
      val cache = Definition.toFiles(
        Definition.realistic ++ List(
          Definition(1, name = Some("Pot"), examine = Some("A clay pot.")),
          Definition(2, name = Some("Pot"), examine = Some("A clay pot."), stackable = 2)
        )
      )

      LocalArchive.servingAt(
        "caches.json" -> List(200 -> LocalArchive.listing),
        LocalArchive.indexPath -> List(200 -> cache.index),
        LocalArchive.itemsPath -> List(200 -> cache.items),
        wiki
      ) { (address, _) =>
        val result = Unsafe.unsafely(scrape(address, target).getOrThrowFiberFailure())
        result.errors shouldBe empty
        result.notes.get should (
          include("cache 2807") and
            include("- Pot: stacking in the bank, stacking in the inventory (game IDs 1, 2)")
        )
      }

      val updated = accepted.copy(examine = "A clay pot.", noteable = false)
      decode[ItemChangeset](Files.readString(changesetIn(target))) shouldBe
        Right(ItemChangeset.empty.copy(modified = List(ItemChangeset.Modified(infobox, accepted, updated))))
    }

    "fails without asking the wiki for anything if the game's data can't be read" in withTarget { target =>
      LocalArchive.servingAt("caches.json" -> List(200 -> LocalArchive.listing), wiki) { (address, requested) =>
        scrape(address, target) match {
          case Exit.Failure(cause) => cause.squash.getMessage should include("404")
          case Exit.Success(result) => fail(s"Unexpectedly succeeded with $result")
        }
        requested() shouldBe List("caches.json", LocalArchive.indexPath)
      }
      Files.readString(changesetIn(target)) shouldBe empty
    }
  }
}
