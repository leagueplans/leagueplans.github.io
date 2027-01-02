package com.leagueplans.scraper.main.runner

import com.leagueplans.common.model.{AcceptedItems, ShopOverrides}
import com.leagueplans.scraper.dumper.shops.ShopDumper
import com.leagueplans.scraper.main.CommandLineArgs
import com.leagueplans.scraper.wiki.http.WikiClient
import com.leagueplans.scraper.wiki.streaming.PageStream
import io.circe.Decoder
import io.circe.parser.decode
import zio.{Chunk, RIO, Scope, Task, Trace, ZIO}

import java.nio.file.{Files, Path}
import scala.util.Try

object ScrapeShopsRunner {
  /** Takes the accepted items from the file that the `original-items` argument names, as for scraping
    * the items. What shops sell is matched with them. The `shop-overrides` argument names the file of
    * corrections to what the wiki says. */
  def make(args: CommandLineArgs, targetDirectory: Path, client: WikiClient): Task[ScrapeShopsRunner] =
    for {
      accepted <- read[AcceptedItems](args, "original-items")
      overrides <- read[ShopOverrides](args, "shop-overrides")
      _ <- ZIO.when(overrides.problems.nonEmpty)(
        ZIO.fail(IllegalArgumentException(overrides.problems.mkString("The shop overrides have mistakes:\n", "\n", "")))
      )
      dumper <- ShopDumper.make(client, accepted, overrides, targetDirectory)
    } yield ScrapeShopsRunner(dumper)

  private def read[T : Decoder](args: CommandLineArgs, name: String): Task[T] =
    for {
      path <- ZIO.fromTry(args.get(name)(path => Try(Path.of(path))))
      contents <- ZIO.attemptBlocking(Files.readString(path))
      value <- ZIO.fromEither(decode[T](contents)).mapError(IllegalArgumentException(s"$path could not be understood", _))
    } yield value
}

final class ScrapeShopsRunner(dumper: ShopDumper) extends ScrapeRunner {
  def run(using Trace): RIO[Scope, Chunk[PageStream.Error]] =
    dumper.dump
}
