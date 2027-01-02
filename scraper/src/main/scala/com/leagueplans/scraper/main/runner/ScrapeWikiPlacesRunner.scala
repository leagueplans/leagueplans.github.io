package com.leagueplans.scraper.main.runner

import com.leagueplans.common.model.{Place, PlaceScrape}
import com.leagueplans.scraper.dumper.JsonDumper
import com.leagueplans.scraper.main.CommandLineArgs
import com.leagueplans.scraper.wiki.http.WikiClient
import com.leagueplans.scraper.wiki.model.PageDescriptor
import com.leagueplans.scraper.wiki.scraper.WikiPlacesScraper
import com.leagueplans.scraper.wiki.streaming.{PageStream, pageRun}
import zio.http.Request
import zio.{Chunk, Task, Trace, ZIO}

import java.nio.file.{Files, Path}
import scala.util.{Failure, Success, Try}

object ScrapeWikiPlacesRunner {
  val fileName = "wikiPlaces.json"

  def make(args: CommandLineArgs, targetDirectory: Path, client: WikiClient): Task[ScrapeWikiPlacesRunner] =
    for {
      dumper <- ZIO.fromTry(makeDumper(targetDirectory))
      sheets <- ArgumentFile.readMapSheets(args)
    } yield ScrapeWikiPlacesRunner(WikiPlacesScraper(client, sheets), dumper)

  private def makeDumper(targetDirectory: Path): Try[JsonDumper[PlaceScrape]] =
    for {
      targetFile <- Try(targetDirectory.resolve(s"dump/data/$fileName"))
      _ <- Try(Files.createDirectories(targetFile.getParent))
      dumper <- JsonDumper.make[PlaceScrape](targetFile)
    } yield dumper

  /** Fails if a request did, as nothing says which pages it was for, and their places would look as if
    * they had gone.
    *
    * A page that transcludes two of the infoboxes is read twice, so its places are kept once.
    */
  private[runner] def collect(errors: Chunk[PageStream.Error], places: Chunk[Place]): Try[PlaceScrape] = {
    val (requests, pages) = errors.partitionMap {
      case (request: Request, error) => Left((request, error))
      case (page: PageDescriptor, _) => Right(page.name.wikiName)
    }

    requests.headOption match {
      case Some((request, error)) =>
        Failure(IllegalStateException(s"Requests that failed: ${requests.size}. The first was to ${request.url.encode}", error))
      case None =>
        Success(PlaceScrape(
          places.distinct.sortBy(place => (place.name, place.x, place.y, place.plane)).toVector,
          pages.distinct.sorted.toList
        ))
    }
  }
}

final class ScrapeWikiPlacesRunner(
  scraper: WikiPlacesScraper,
  dumper: JsonDumper[PlaceScrape]
) extends ScrapeRunner {
  def run(using Trace): Task[Chunk[PageStream.Error]] =
    for {
      (errors, pages) <- scraper.scrape.pageRun
      scrape <- ZIO.fromTry(ScrapeWikiPlacesRunner.collect(errors, pages.flatMap((_, places) => places)))
      _ <- ZIO.fromTry(dumper.dump(scrape))
    } yield errors
}
