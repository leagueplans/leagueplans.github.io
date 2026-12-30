package com.leagueplans.scraper.main.runner

import com.leagueplans.common.model.{AcceptedItems, InfoboxKey, ItemData}
import com.leagueplans.gamecache.{CacheArchive, GameItems}
import com.leagueplans.scraper.dumper.items.{GameDataReport, ItemDumper}
import com.leagueplans.scraper.main.CommandLineArgs
import com.leagueplans.scraper.reporter.RunResult
import com.leagueplans.scraper.wiki.http.WikiClient
import com.leagueplans.scraper.wiki.scraper.ItemsScraper
import io.circe.parser.decode
import zio.{RIO, Scope, Task, Trace, ZIO}

import java.nio.file.{Files, Path}
import scala.util.{Success, Try}

object ScrapeItemsRunner {
  def make(
    args: CommandLineArgs,
    targetDirectory: Path,
    client: WikiClient
  )(using Trace): Task[ScrapeItemsRunner] =
    for {
      originalItems <- ZIO.fromTry(loadOriginalData(args))
      scraper <- ZIO.fromTry(ItemsScraper.make(args, client, originalItems))
      dumper <- ItemDumper.make(originalItems, targetDirectory)
    } yield ScrapeItemsRunner(CacheArchive(), scraper, dumper)

  /** The accepted item data named by the `original-items` argument. None has been accepted
    * yet if the file doesn't exist.
    */
  private def loadOriginalData(args: CommandLineArgs): Try[Map[InfoboxKey, ItemData]] =
    args.get("original-items")(path => Try(Path.of(path))).flatMap(path =>
      Try(Files.exists(path)).flatMap {
        case true =>
          for {
            contents <- Try(Files.readString(path))
            accepted <- decode[AcceptedItems](contents).toTry
          } yield accepted.data.toMap

        case false => Success(Map.empty)
      }
    )
}

final class ScrapeItemsRunner(archive: CacheArchive, scraper: ItemsScraper, dumper: ItemDumper) extends ScrapeRunner {
  def run(using Trace): RIO[Scope, RunResult] =
    for {
      // First, so that the scrape fails here if the game's data can't be read. Going on without it
      // would put the wiki's mistakes back.
      gameItems <- ZIO.attemptBlockingInterrupt(GameItems.fetch(archive))
      (errorStream, itemStream) <- scraper.scrape.partitionEither(ZIO.succeed(_))
      fork <- errorStream.runCollect.forkScoped
      scraped <- itemStream.run(dumper.sink(gameItems.byID))
      errors <- fork.join
      _ <- dumper.dumpChangeset(scraped.items, errors)
    } yield RunResult(errors, Some(GameDataReport.format(gameItems.source, scraped.disputes)))
}
