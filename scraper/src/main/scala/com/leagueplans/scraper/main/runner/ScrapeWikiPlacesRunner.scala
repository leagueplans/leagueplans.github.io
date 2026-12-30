package com.leagueplans.scraper.main.runner

import com.leagueplans.common.model.Place
import com.leagueplans.scraper.dumper.JsonDumper
import com.leagueplans.scraper.reporter.RunResult
import com.leagueplans.scraper.wiki.http.WikiClient
import com.leagueplans.scraper.wiki.scraper.WikiPlacesScraper
import com.leagueplans.scraper.wiki.streaming.pageRun
import zio.{Task, Trace, ZIO}

import java.nio.file.{Files, Path}
import scala.util.Try

object ScrapeWikiPlacesRunner {
  /** Where the app reads them from, under its data directory */
  val fileName = "wikiPlaces.json"

  def make(targetDirectory: Path, client: WikiClient): Task[ScrapeWikiPlacesRunner] =
    ZIO.fromTry(
      for {
        targetFile <- Try(targetDirectory.resolve(s"dump/data/$fileName"))
        _ <- Try(Files.createDirectories(targetFile.getParent))
        dumper <- JsonDumper.make[Vector[Place]](targetFile)
      } yield ScrapeWikiPlacesRunner(WikiPlacesScraper(client), dumper)
    )
}

final class ScrapeWikiPlacesRunner(
  scraper: WikiPlacesScraper,
  dumper: JsonDumper[Vector[Place]]
) extends ScrapeRunner {
  /** A page that transcludes both infoboxes is read twice, so its places are kept once */
  def run(using Trace): Task[RunResult] =
    for {
      (errors, pages) <- scraper.scrape.pageRun
      places = pages.flatMap((_, places) => places).distinct.sortBy(place => (place.name, place.x, place.y, place.plane))
      _ <- ZIO.fromTry(dumper.dump(places.toVector))
    } yield RunResult(errors)
}
