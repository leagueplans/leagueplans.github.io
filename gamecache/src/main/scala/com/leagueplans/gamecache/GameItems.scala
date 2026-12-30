package com.leagueplans.gamecache

import net.runelite.cache.definitions.ItemDefinition
import net.runelite.cache.definitions.loaders.ItemLoader
import net.runelite.cache.fs.{ArchiveFiles, Container, FSFile}
import net.runelite.cache.index.IndexData
import org.slf4j.LoggerFactory

import scala.jdk.CollectionConverters.*
import scala.util.control.NonFatal

object GameItems {
  private val logger = LoggerFactory.getLogger(getClass)

  /** The cache's index of game settings, and the group in it that holds every item's definition. The
    * indexes are themselves the groups of index 255. */
  private val configIndex = 2
  private val itemGroup = 10

  /** Many times what's needed: the index is 1.3 KB as of 2026-12, and the items 0.7 MB */
  private val maxBytes = 16L << 20

  /** What the game calls an item that has been removed from it. Its other fields are mostly blank. An
    * item that never had a name has a default one, "null", instead. */
  private val removed = "Null"

  /** Far fewer than the 4,700 items that have a noted form as of 2026-12 */
  private[gamecache] val minNoteable = 1000

  /** Reads the items in the game's newest cache.
    *
    * It downloads only the two files that hold them, rather than the whole cache.
    */
  def fetch(archive: CacheArchive): GameItems = {
    val cache = archive.findNewest()
    logger.info(s"Reading the items in ${cache.describe}")
    val index = archive.download(cache, s"archives/255/groups/$configIndex.dat", maxBytes)
    val items = archive.download(cache, s"archives/$configIndex/groups/$itemGroup.dat", maxBytes)
    val byID =
      try read(index, items)
      catch {
        case NonFatal(error) =>
          throw IllegalStateException(s"Couldn't read the items in ${cache.describe}: ${error.getMessage}", error)
      }
    GameItems(cache, byID)
  }

  /** @param index the index of the game's settings, as the archive has it
    * @param items the group of every item's definition, as the archive has it
    */
  private[gamecache] def read(index: Array[Byte], items: Array[Byte]): Map[Int, GameItem] = {
    val definitions = load(index, items)
    checkNotes(definitions)
    definitions
      .filter((_, definition) => link(definition, definitions) && definition.getName != removed)
      .map((id, definition) => id -> GameItem.from(definition))
  }

  private def load(index: Array[Byte], items: Array[Byte]): Map[Int, ItemDefinition] = {
    val indexData = IndexData()
    indexData.load(Container.decompress(index, null).data)
    val group =
      indexData.getArchives.find(_.getId == itemGroup).getOrElse(throw IllegalStateException("The index has no items"))

    val container = Container.decompress(items, null)
    if (container.crc != group.getCrc)
      throw IllegalStateException("The items are damaged, or aren't the ones that the index describes")

    val files = ArchiveFiles()
    group.getFiles.foreach(file => files.addFile(FSFile(file.getId)))
    files.loadContents(container.data)

    val loader = ItemLoader()
    files.getFiles.asScala.map(file => file.getFileId -> loader.load(file.getFileId, file.getContents)).toMap
  }

  /** Checks that the library understood the definitions, as it only logs a warning for data that it
    * doesn't know, and misreads whatever follows.
    *
    * An item with a noted form gives its note's ID, and the note gives the item's. Both are checked,
    * since one that lost its ID wouldn't be noticed from its own side.
    */
  private def checkNotes(definitions: Map[Int, ItemDefinition]): Unit = {
    val (notes, items) = definitions.values.toList.partition(GameItem.isNote)
    val noteable = items.filter(GameItem.hasNote)
    if (noteable.size < minNoteable)
      throw IllegalStateException(s"Only ${noteable.size} items can be noted, so the items were probably misread")

    def check(checked: List[ItemDefinition], description: String)(isOther: ItemDefinition => Boolean): Unit = {
      val matched =
        checked.count(one =>
          definitions.get(one.getNotedID).exists(other => isOther(other) && other.getNotedID == one.getId)
        )
      if (matched < checked.size * 0.99)
        throw IllegalStateException(
          s"Only $matched of the ${checked.size} $description, so the items were probably misread"
        )
    }

    check(noteable, "items that can be noted match their notes")(GameItem.isNote)
    check(notes, "notes match their items")(GameItem.hasNote)
  }

  /** Fills in what an item takes from others, as the game does. A note, for example, takes its name
    * from its item, and always stacks.
    *
    * @return whether the others are in the cache. If not, too little is known of the item to use it.
    */
  private def link(definition: ItemDefinition, all: Map[Int, ItemDefinition]): Boolean = {
    def from(template: Int, item: Int)(fill: (ItemDefinition, ItemDefinition) => Unit): Boolean =
      template == -1 || all.get(template).zip(all.get(item)).map(fill(_, _)).nonEmpty

    from(definition.getNotedTemplate, definition.getNotedID)(definition.linkNote) &&
      from(definition.getBoughtTemplateId, definition.getBoughtId)(definition.linkBought) &&
      from(definition.getPlaceholderTemplateId, definition.getPlaceholderId)(definition.linkPlaceholder)
  }
}

/** The items in one of the game's caches, by their IDs in the game, without those that have been
  * removed from it */
final case class GameItems(source: CacheArchive.Entry, byID: Map[Int, GameItem])
