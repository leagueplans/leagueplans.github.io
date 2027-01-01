package com.leagueplans.scraper.main.runner

import com.leagueplans.common.model.AcceptedItems
import com.leagueplans.scraper.dumper.shops.ShopDumper
import com.leagueplans.scraper.main.CommandLineArgs
import com.leagueplans.scraper.wiki.http.WikiClient
import com.leagueplans.scraper.wiki.streaming.PageStream
import io.circe.parser.decode
import zio.{Chunk, RIO, Scope, Task, Trace, ZIO}

import java.nio.file.{Files, Path}
import scala.util.Try

object ScrapeShopsRunner {
  /** Takes the accepted items from the file that the `original-items` argument names, as for scraping
    * the items. What shops sell is matched with them. */
  def make(args: CommandLineArgs, targetDirectory: Path, client: WikiClient): Task[ScrapeShopsRunner] =
    for {
      path <- ZIO.fromTry(args.get("original-items")(path => Try(Path.of(path))))
      contents <- ZIO.attemptBlocking(Files.readString(path))
      accepted <- ZIO.fromEither(decode[AcceptedItems](contents))
      dumper <- ShopDumper.make(client, accepted, targetDirectory)
    } yield ScrapeShopsRunner(dumper)
}

final class ScrapeShopsRunner(dumper: ShopDumper) extends ScrapeRunner {
  def run(using Trace): RIO[Scope, Chunk[PageStream.Error]] =
    dumper.dump.as(Chunk.empty)
}
