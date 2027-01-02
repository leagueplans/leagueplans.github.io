package com.leagueplans.scraper.main.runner

import com.leagueplans.common.model.Place
import com.leagueplans.scraper.dumper.JsonDumper
import com.leagueplans.scraper.main.CommandLineArgs
import com.leagueplans.scraper.wiki.http.WikiClient
import com.leagueplans.scraper.wiki.scraper.WikiPlacesScraper
import com.leagueplans.scraper.wiki.streaming.{PageStream, pageRun}
import zio.{Chunk, Task, Trace, ZIO}

import java.nio.file.{Files, Path}
import scala.util.Try

object ScrapeWikiPlacesRunner {
  /** Where the app reads them from, under its data directory */
  val fileName = "wikiPlaces.json"

  def make(args: CommandLineArgs, targetDirectory: Path, client: WikiClient): Task[ScrapeWikiPlacesRunner] =
    for {
      dumper <- ZIO.fromTry(makeDumper(targetDirectory))
      sheets <- ArgumentFile.readMapSheets(args)
    } yield ScrapeWikiPlacesRunner(WikiPlacesScraper(client, sheets), dumper)

  private def makeDumper(targetDirectory: Path): Try[JsonDumper[Vector[Place]]] =
    for {
      targetFile <- Try(targetDirectory.resolve(s"dump/data/$fileName"))
      _ <- Try(Files.createDirectories(targetFile.getParent))
      dumper <- JsonDumper.make[Vector[Place]](targetFile)
    } yield dumper
}

final class ScrapeWikiPlacesRunner(
  scraper: WikiPlacesScraper,
  dumper: JsonDumper[Vector[Place]]
) extends ScrapeRunner {
  /** A page that transcludes both infoboxes is read twice, so its places are kept once */
  def run(using Trace): Task[Chunk[PageStream.Error]] =
    for {
      (errors, pages) <- scraper.scrape.pageRun
      places = pages.flatMap((_, places) => places).distinct.sortBy(place => (place.name, place.x, place.y, place.plane))
      _ <- ZIO.fromTry(dumper.dump(places.toVector))
    } yield errors
}
