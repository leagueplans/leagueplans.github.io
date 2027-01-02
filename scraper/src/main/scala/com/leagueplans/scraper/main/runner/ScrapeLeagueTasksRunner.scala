package com.leagueplans.scraper.main.runner

import com.leagueplans.common.model.LeagueTask
import com.leagueplans.scraper.dumper.JsonDumper
import com.leagueplans.scraper.main.CommandLineArgs
import com.leagueplans.scraper.reporter.RunResult
import com.leagueplans.scraper.wiki.http.WikiClient
import com.leagueplans.scraper.wiki.scraper.leagues.*
import com.leagueplans.scraper.wiki.streaming.pageRun
import zio.{Task, Trace, ZIO}

import java.nio.file.{Files, Path}
import scala.util.{Failure, Success, Try}

object ScrapeLeagueTasksRunner {
  def make(
    args: CommandLineArgs,
    targetDirectory: Path,
    client: WikiClient
  )(using Trace): Task[ScrapeLeagueTasksRunner] =
    for {
      scraper <- makeScraper(args, client)
      dumper <- makeDumper(targetDirectory)
    } yield ScrapeLeagueTasksRunner(scraper, dumper)

  private def makeScraper(args: CommandLineArgs, client: WikiClient)(using Trace): Task[LeagueTasksScraper] =
    ZIO.fromTry(args.get("league") {
      case "1" => Success(TwistedTasksScraper.make(client))
      case "2" => Success(TrailblazerTasksScraper.make(client))
      case "3" => Success(ShatteredRelicsTasksScraper.make(client))
      case "4" => Success(TrailblazerReloadedTasksScraper.make(client))
      case "5" => Success(RagingEchoesTasksScraper.make(client))
      case "6" => Success(DemonicPactsTasksScraper.make(client))
      case s => Failure(IllegalArgumentException(s"Unexpected league number [$s]"))
    }).flatten

  private def makeDumper(targetDirectory: Path): Task[JsonDumper[Vector[LeagueTask]]] =
    ZIO.fromTry(
      for {
        targetFile <- Try(targetDirectory.resolve("dump/data/tasks.json"))
        _ <- Try(Files.createDirectories(targetFile.getParent))
        dumper <- JsonDumper.make[Vector[LeagueTask]](targetFile)
      } yield dumper
    )
}

final class ScrapeLeagueTasksRunner(
  scraper: LeagueTasksScraper,
  dumper: JsonDumper[Vector[LeagueTask]]
) extends ScrapeRunner {
  def run(using Trace): Task[RunResult] =
    for {
      (errors, tasks) <- scraper.scrape.pageRun
      _ <- ZIO.fromTry(dumper.dump(
        tasks.map((_, task) => task).toVector.sorted
      ))
    } yield RunResult(errors)
}
