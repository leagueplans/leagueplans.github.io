package com.leagueplans.scraper.dumper.shops

import com.leagueplans.common.model.{AcceptedItems, ShopScrape}
import com.leagueplans.scraper.dumper.JsonDumper
import com.leagueplans.scraper.wiki.decoder.shops.StorelineRowDecoder
import com.leagueplans.scraper.wiki.http.WikiClient
import com.leagueplans.scraper.wiki.model.StorelineRow
import io.circe.{Decoder, Json}
import zio.{Task, Trace, ZIO}

import java.nio.file.{Files, Path}
import scala.util.Try

object ShopDumper {
  def make(client: WikiClient, accepted: AcceptedItems, targetDirectory: Path): Task[ShopDumper] =
    ZIO.fromTry(
      for {
        target <- Try(targetDirectory.resolve("dump/data/shops.json"))
        _ <- Try(Files.createDirectories(target.getParent))
        dumper <- JsonDumper.make[ShopScrape](target)
      } yield ShopDumper(client, accepted, dumper)
    )
}

/** Reads every shop on the wiki, and writes them to a file. Their items are given by our own IDs. */
final class ShopDumper(client: WikiClient, accepted: AcceptedItems, dumper: JsonDumper[ShopScrape]) {
  def dump(using Trace): Task[Unit] =
    for {
      rows <- fetchRows[StorelineRow]("storeline", StorelineRowDecoder.columns)(using StorelineRowDecoder.given_Decoder_StorelineRow)
      infoboxes <- fetchRows[ItemMatcher.Infobox]("infobox_item", ItemMatcher.Infobox.columns)
      pages = rows.map(_.page).distinct
      names = rows.flatMap(row => List(row.item, row.currency)).map(_.takeWhile(_ != '#')).filter(_.nonEmpty).distinct
      resolved <- client.resolveTitles((pages ++ names).distinct)
      pageIDs = pages.flatMap(page => resolved.get(page).flatMap(_.pageID).map(page -> _)).toMap
      scrape = ShopAssembler.assemble(rows, pageIDs, ItemMatcher(resolved, infoboxes, accepted))
      _ <- ZIO.logInfo(s"Found ${scrape.shops.size} shops, selling ${scrape.shops.map(_.lines.size).sum} things")
      _ <- ZIO.fromTry(dumper.dump(scrape))
    } yield ()

  private def fetchRows[T : Decoder](table: String, columns: List[String])(using Trace): Task[List[T]] =
    client
      .fetchBucketRows(s"bucket('$table').select(${columns.map(column => s"'$column'").mkString(",")})")
      .flatMap(rows => ZIO.foreach(rows)(row => ZIO.fromEither(Json.fromJsonObject(row).as[T])))
}
