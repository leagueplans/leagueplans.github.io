package com.leagueplans.scraper.dumper.items

import cats.data.NonEmptyList
import com.leagueplans.common.model.{InfoboxKey, Item, ItemChangeset, ItemData}
import com.leagueplans.gamecache.GameItem
import com.leagueplans.scraper.dumper.{ImageDumper, JsonDumper}
import com.leagueplans.scraper.telemetry.Metric
import com.leagueplans.scraper.wiki.model.WikiItem.GameID
import com.leagueplans.scraper.wiki.model.{Page, PageDescriptor, WikiItem}
import com.leagueplans.scraper.wiki.streaming.PageStream
import zio.http.Request
import zio.stream.{ZPipeline, ZSink}
import zio.{Chunk, Task, Trace, ZIO}

import java.nio.file.{Files, Path}
import scala.util.Try

object ItemDumper {
  /** @param disputes the items whose game IDs differ in the game's data */
  final case class Scraped(items: Map[InfoboxKey, ItemData], disputes: List[GameDataReport.Dispute])

  private type PipelineOutput = (
    key: InfoboxKey,
    item: ItemData,
    maybeDispute: Option[GameDataReport.Dispute],
    images: Chunk[(Path, Array[Byte])]
  )

  private type DescribedImage = (image: ItemData.Image, maybeData: Option[Array[Byte]])

  def make(
    originalItems: Map[InfoboxKey, ItemData],
    targetDirectory: Path
  )(using Trace): Task[ItemDumper] =
    for {
      dumpDirectory <- ZIO.fromTry(makeDirectories(targetDirectory, "dump"))
      changesetDumper <- ZIO.fromTry(makeChangesetDumper(dumpDirectory))
      iconDumper <- makeIconDumper(dumpDirectory)
      itemCounter <- Metric.makeCounter("items.item-dumper.items")
    } yield ItemDumper(originalItems, changesetDumper, iconDumper, itemCounter)

  private def makeDirectories(targetDirectory: Path, relativePath: String): Try[Path] =
    for {
      directory <- Try(targetDirectory.resolve(relativePath))
      _ <- Try(Files.createDirectories(directory))
    } yield directory

  private def makeChangesetDumper(directory: Path): Try[JsonDumper[ItemChangeset]] =
    for {
      dataDirectory <- makeDirectories(directory, "data")
      path <- Try(dataDirectory.resolve("changeset.json"))
      dumper <- JsonDumper.make[ItemChangeset](path)
    } yield dumper

  private def makeIconDumper(dumpDirectory: Path)(using Trace): Task[ImageDumper] =
    for {
      imagesDirectory <- ZIO.attempt(dumpDirectory.resolve("dynamic/assets/images/items"))
      imageDumper <- ImageDumper.make("items", imagesDirectory)
    } yield imageDumper

  private[items] def toItemData(
    item: WikiItem,
    images: NonEmptyList[ItemData.Image],
    gameItems: Map[Int, GameItem]
  ): (ItemData, Option[GameDataReport.Dispute]) = {
    val WikiItem.Infoboxes(pageName, version, infobox, maybeBonuses) = item.infoboxes
    val liveIDs = infobox.ids.collect { case GameID.Live(raw) => raw }
    val fields = GameFields.resolve(infobox, maybeBonuses.map(_.equipmentType), gameItems)

    val data = ItemData(
      liveIDs.headOption,
      // The infobox version is kept apart, in the item's InfoboxKey
      pageName.wikiName,
      fields.examine,
      images,
      fields.bankable,
      fields.stackable,
      fields.noteable,
      fields.equipmentType
    )
    val maybeDispute = Option.when(fields.disputed.nonEmpty)(
      GameDataReport.Dispute(Item.fullName(pageName.wikiName, version.raw), liveIDs, fields.disputed)
    )
    (data, maybeDispute)
  }
}

final class ItemDumper(
  originalItems: Map[InfoboxKey, ItemData],
  changesetDumper: JsonDumper[ItemChangeset],
  iconDumper: ImageDumper,
  itemCounter: Metric.Counter[Long]
) {
  /** Writes out the icons, and collects the items for [[dumpChangeset]].
    *
    * @param gameItems the game's own data for its items, by their IDs in the game
    */
  def sink(gameItems: Map[Int, GameItem])(using Trace): ZSink[Any, Throwable, Page[WikiItem], Nothing, ItemDumper.Scraped] =
    pipeline(gameItems).tap(_ => itemCounter.increment) >>> (itemSink <&> iconSink)

  /** Written only once the scrape's errors are known as well as its items, since a page
    * that failed to parse must not be reported as removed.
    */
  def dumpChangeset(
    items: Map[InfoboxKey, ItemData],
    errors: Chunk[PageStream.Error]
  ): Task[Unit] = {
    val (failedPages, failedRequests) =
      errors.toList.partitionMap {
        case (page: PageDescriptor, _) => Left((page.id: Int) -> page.name.wikiName)
        case (request: Request, _) => Right(s"${request.method.render} ${request.url.encode}")
      }

    val changeset =
      ChangesetComputer.compute(originalItems, items, failedPages.toMap, failedRequests.distinct)

    ZIO.fromTry(changesetDumper.dump(changeset))
  }

  private def pipeline(gameItems: Map[Int, GameItem])(using Trace): ZPipeline[Any, Nothing, Page[WikiItem], ItemDumper.PipelineOutput] =
    ZPipeline.map((page, wikiItem) =>
      val infoboxKey = InfoboxKey(page.id, wikiItem.infoboxes.version.raw)
      // Hashed once and kept alongside its bytes, so that the description of an image and
      // the decision to write it out cannot fall out of step. An icon that wasn't downloaded
      // is the accepted one, and has no bytes to write.
      val images: NonEmptyList[ItemDumper.DescribedImage] =
        wikiItem.images.map(image =>
          image.content match {
            case WikiItem.Image.Content.Downloaded(data) =>
              (ItemData.Image(image.bin, image.fileName.extension, ImageHash.of(data), image.wikiSHA1), Some(data))
            case WikiItem.Image.Content.Accepted(hash) =>
              (ItemData.Image(image.bin, image.fileName.extension, hash, image.wikiSHA1), None)
          }
        )

      val (item, maybeDispute) = ItemDumper.toItemData(wikiItem, images.map(_.image), gameItems)
      (infoboxKey, item, maybeDispute, toImages(infoboxKey, images))
    )

  private def itemSink(using Trace): ZSink[Any, Nothing, ItemDumper.PipelineOutput, Nothing, ItemDumper.Scraped] =
    ZSink
      .collectAll[(InfoboxKey, ItemData, Option[GameDataReport.Dispute])]
      .contramap[ItemDumper.PipelineOutput](data => (data.key, data.item, data.maybeDispute))
      .map(items =>
        ItemDumper.Scraped(items.map((key, item, _) => key -> item).toMap, items.flatMap((_, _, dispute) => dispute).toList)
      )

  private def iconSink(using Trace): ZSink[Any, Throwable, ItemDumper.PipelineOutput, Nothing, Unit] =
    ZSink
      .foreach[Any, Throwable, (Path, Array[Byte])]((path, icon) => iconDumper.dump(path, icon))
      .contramapChunks[Chunk[(Path, Array[Byte])]](_.flatten)
      .contramap[ItemDumper.PipelineOutput](data => Chunk.fromIterator(data.images.iterator))

  /** The images to write out for this item, which is only those that have actually
    * changed.
    *
    * A run dumps every image it downloads unless told otherwise, which produces tens of
    * thousands of files whose contents are already on disk. Comparing against the accepted
    * data leaves only the images a reviewer has yet to see.
    */
  private def toImages(
    key: InfoboxKey,
    images: NonEmptyList[ItemDumper.DescribedImage]
  ): Chunk[(Path, Array[Byte])] = {
    val acceptedHashes =
      originalItems
        .get(key)
        .fold(Map.empty[Int, String])(_.images.toList.map(i => i.bin.floor -> i.hash).toMap)

    Chunk.fromIterator(
      images
        .toList
        .iterator
        .collect {
          case (image, Some(data)) if !acceptedHashes.get(image.bin.floor).contains(image.hash) =>
            Path.of(s"${ItemChangeset.imageDirectory(key)}/${image.fileName}") -> data
        }
    )
  }
}
