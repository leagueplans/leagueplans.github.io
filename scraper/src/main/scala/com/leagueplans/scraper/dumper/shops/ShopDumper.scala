package com.leagueplans.scraper.dumper.shops

import com.leagueplans.common.model.{AcceptedItems, ShopOverrides, ShopScrape}
import com.leagueplans.scraper.dumper.JsonDumper
import com.leagueplans.scraper.maps.MapSheets
import com.leagueplans.scraper.wiki.decoder.shops.{ShopOwnerDecoder, ShopPageDecoder, ShopTradeDecoder, StorelineRowDecoder}
import com.leagueplans.scraper.wiki.http.{WikiClient, WikiContentType, WikiSelector}
import com.leagueplans.scraper.wiki.model.{Page, PageDescriptor, ShopOwner, ShopPage, ShopTrade, StorelineRow}
import com.leagueplans.scraper.wiki.parser.TermParser
import com.leagueplans.scraper.wiki.streaming.*
import io.circe.{Decoder, Json}
import zio.{Chunk, Task, Trace, UIO, ZIO}

import java.nio.file.{Files, Path}
import scala.util.Try

object ShopDumper {
  def make(
    client: WikiClient,
    accepted: AcceptedItems,
    overrides: ShopOverrides,
    sheets: MapSheets,
    targetDirectory: Path
  ): Task[ShopDumper] =
    ZIO.fromTry(
      for {
        target <- Try(targetDirectory.resolve("dump/data/shops.json"))
        _ <- Try(Files.createDirectories(target.getParent))
        dumper <- JsonDumper.make[ShopScrape](target)
      } yield ShopDumper(client, accepted, overrides, sheets, dumper)
    )
}

/** Reads every shop on the wiki, and writes them to a file, unless any of it failed. Their items are
  * given by our own IDs. */
final class ShopDumper(
  client: WikiClient,
  accepted: AcceptedItems,
  overrides: ShopOverrides,
  sheets: MapSheets,
  dumper: JsonDumper[ShopScrape]
) {
  def dump(using Trace): Task[Chunk[PageStream.Error]] =
    for {
      rows <- fetchRows[StorelineRow]("storeline", StorelineRowDecoder.columns)(using StorelineRowDecoder.given_Decoder_StorelineRow)
      infoboxes <- fetchRows[ItemMatcher.Infobox]("infobox_item", ItemMatcher.Infobox.columns)
      pages = rows.map(_.page).distinct
      recipes <- fetchRows[ShopTrade]("recipe", ShopTradeDecoder.columns)(using ShopTradeDecoder.given_Decoder_ShopTrade)
      owners <- fetchRows[ShopOwner]("infobox_shop", ShopOwnerDecoder.columns)(using ShopOwnerDecoder.given_Decoder_ShopOwner)
      trades = ShopTrades.byShop(recipes, pages, owners)
      traded = trades.values.flatten.flatMap(trade => trade.item :: trade.materials.map(_._1)).toList
      replacements = overrides.shops.flatMap(_.items.values.flatten)
      names = (rows.flatMap(row => List(row.item, row.currency)) ++ traded ++ replacements).map(_.takeWhile(_ != '#')).filter(_.nonEmpty).distinct
      resolved <- client.resolveTitles((pages ++ names).distinct)
      pageIDs = pages.flatMap(page => resolved.get(page).flatMap(_.pageID).map(page -> _)).toMap
      equipment <- fetchRows[ShopKinds.Equipment]("infobox_bonuses", ShopKinds.Equipment.columns)
      (gardenerErrors, gardeners) <- client.fetchAllMembers(PageDescriptor.Name.Category("Group of Advanced Gardeners")).pageRun
      (pageErrors, shopPages) <- fetchPages(pages)
      details = ShopAssembler.Details(
        pageIDs,
        shopPages.map((page, details) => page.name.wikiName -> details).toMap,
        gardeners.map((page, _) => page.name.wikiName).toSet,
        equipment.map(equipment => equipment.item -> equipment).toMap,
        trades
      )
      scrape = ShopAssembler.assemble(rows, details, ItemMatcher(resolved, infoboxes, accepted), overrides, sheets)
      _ <- ZIO.logInfo(s"Found ${scrape.shops.size} shops, selling ${scrape.shops.map(_.lines.size).sum} things")
      errors = gardenerErrors ++ pageErrors
      // Shops whose pages are missing would look as if they had left the map
      _ <- ZIO.when(errors.isEmpty)(ZIO.fromTry(dumper.dump(scrape)))
    } yield errors

  private def fetchPages(titles: List[String])(using Trace): UIO[(Chunk[PageStream.Error], Chunk[Page[ShopPage]])] =
    client
      .fetch(WikiSelector.Pages(titles.map(PageDescriptor.Name.from).toVector), WikiContentType.Revisions)
      .pageMapEither(TermParser.parse)
      .pageMap(ShopPageDecoder.decode)
      .pageRun

  private def fetchRows[T : Decoder](table: String, columns: List[String])(using Trace): Task[List[T]] =
    client
      .fetchBucketRows(s"bucket('$table').select(${columns.map(column => s"'$column'").mkString(",")})")
      .flatMap(rows => ZIO.foreach(rows)(row => ZIO.fromEither(Json.fromJsonObject(row).as[T])))
}
