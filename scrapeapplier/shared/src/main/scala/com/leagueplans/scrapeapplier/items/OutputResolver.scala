package com.leagueplans.scrapeapplier.items

import cats.data.NonEmptyList
import com.leagueplans.common.model.AcceptedItems.Retirement
import com.leagueplans.common.model.{AcceptedItems, InfoboxKey, Item, ItemChangeset, ItemData, RetiredItem}
import com.leagueplans.scrapeapplier.items.ReviewDecisions.Removal

object OutputResolver {

  /** An item's images to be promoted from the scrape's dump into the accepted icons. */
  final case class ImageCopy(from: InfoboxKey, to: Item.ID, images: NonEmptyList[ItemData.Image]) {
    /** The scrape's folder for the item, which only holds the images that changed */
    def source: List[String] =
      ItemFiles.dumpImages ++ ItemChangeset.imageDirectory(from).split('/')

    /** The item's folder of accepted icons */
    def destination: List[String] =
      ItemFiles.icons :+ to.toString

    def fileNames: Set[String] =
      images.toList.map(_.fileName).toSet

    /** The icons that the app would show as broken, given the files in both folders */
    def missing(available: Set[String]): List[String] =
      (fileNames -- available).toList.sorted.map(name => s"Item $to would have no icon $name")
  }

  final case class Resolution(
    idMap: IDMap,
    baseline: Vector[(InfoboxKey, ItemData)],
    items: Vector[Item],
    imagesToCopy: List[ImageCopy],
    imagesToDelete: List[Item.ID],
    retired: Map[Item.ID, Retirement]
  ) {
    /** The retired items as the app reads them */
    def retiredItems: Vector[RetiredItem] =
      retired.toVector.sortBy((id, _) => id: Int).map {
        case (id, Retirement.MergedInto(into)) => RetiredItem.MergedInto(id, into)
        case (id, Retirement.Gone(key, data)) => RetiredItem.Gone(toItem(id, key, data))
      }

    /** The accepted data and its IDs, as they're saved together. Every accepted item has an ID,
      * since an item is only accepted along with the ID it's given.
      */
    def accepted: AcceptedItems =
      AcceptedItems(
        idMap.nextID,
        baseline.map((key, data) =>
          (key, idMap.get(key).getOrElse(throw IllegalStateException(s"No ID for accepted item $key")), data)
        ),
        retired
      )
  }

  /** Works out everything the review implies, without touching the file system.
    *
    * Kept separate from the writing so that the part which decides where an item's ID goes
    * — the part that quietly breaks plans when it is wrong — can be exercised on its own.
    */
  def resolve(
    changeset: ItemChangeset,
    idMap: IDMap,
    baseline: Vector[(InfoboxKey, ItemData)],
    retired: Map[Item.ID, Retirement],
    decisions: ReviewDecisions
  ): Resolution = {
    val accepted = baseline.toMap
    val modifiedByKey = changeset.modified.map(m => m.key -> m).toMap
    val reimagedByKey = changeset.reimaged.toMap
    val addedByKey = changeset.added.toMap

    // A page move hands the removed item's ID to whichever added item replaced it, so the
    // plans referring to it carry on working.
    val inherited =
      decisions.removals.collect {
        case (removedKey, Some(Removal.MovedTo(addedKey))) if idMap.get(removedKey).isDefined =>
          addedKey -> idMap.get(removedKey).get
      }

    val (freshIDs, _) =
      IDAllocator
        .from(idMap)
        .allocateAll(changeset.added.map(_._1).filterNot(inherited.contains).sorted)

    val idsForAdded = inherited ++ freshIDs

    // Every removal that leaves the data files: the retired ones, and page moves too,
    // whose item carries on under the added key. Wider than `ReviewDecisions.retiredKeys`,
    // which holds only the items whose ID stops existing.
    val departingKeys =
      decisions.removals.collect {
        case (key, Some(Removal.MergedInto(_) | Removal.Gone | Removal.MovedTo(_))) => key
      }.toSet

    val survivingBaseline =
      (accepted.keySet -- departingKeys)
        .toVector
        .map(key => key -> resolveAccepted(key, accepted, modifiedByKey, reimagedByKey, decisions))

    val newEntries = changeset.added.filter((key, _) => idsForAdded.contains(key))

    // Merged by key rather than appended: an Apply that is repeated meets added items the
    // earlier attempt already wrote into the accepted data, and they must not appear twice.
    val newBaseline = (survivingBaseline.toMap ++ newEntries).toVector.sortBy(_._1)

    val newMappings =
      (idMap.mappings -- departingKeys) ++ idsForAdded

    val newIDMap =
      IDMap(
        mappings = newMappings,
        nextID = math.max(idMap.nextID, freshIDs.values.map(_ + 1).maxOption.getOrElse(0))
      )

    Resolution(
      idMap = newIDMap,
      baseline = newBaseline,
      items = toItems(newBaseline, newMappings),
      imagesToCopy = imagesToCopy(changeset, addedByKey, idsForAdded, newMappings, decisions),
      imagesToDelete = mergedIDs(decisions, idMap),
      retired = retire(retired, decisions, idMap, accepted)
    )
  }

  /** The data to keep for an item that survived, which depends on what the reviewer did
    * with it. A rejected modification keeps its accepted data, and so is reported again by
    * the next scrape.
    */
  private def resolveAccepted(
    key: InfoboxKey,
    accepted: Map[InfoboxKey, ItemData],
    modified: Map[InfoboxKey, ItemChangeset.Modified],
    reimaged: Map[InfoboxKey, NonEmptyList[ItemData.Image]],
    decisions: ReviewDecisions
  ): ItemData =
    modified.get(key) match {
      case Some(change) if !decisions.rejectedModifications.contains(key) => change.updated
      case Some(change) => change.original
      case None =>
        // Recording the new hashes is what stops the same items being reported as reimaged
        // by every scrape from here on.
        reimaged.get(key).fold(accepted(key))(images => accepted(key).copy(images = images))
    }

  private def toItems(
    baseline: Vector[(InfoboxKey, ItemData)],
    mappings: Map[InfoboxKey, Item.ID]
  ): Vector[Item] =
    baseline
      .flatMap((key, data) => mappings.get(key).map(toItem(_, key, data)))
      .sorted

  private def toItem(id: Item.ID, key: InfoboxKey, data: ItemData): Item =
    Item(
      id = id,
      gameID = data.gameID,
      name = data.name,
      examine = data.examine,
      // The app addresses images by item ID, while the scrape addresses them by wiki page.
      images = data.images.map(image => (image.bin, Item.Image.Path(s"$id/${image.fileName}"))),
      bankable = data.bankable,
      stackable = data.stackable,
      noteable = data.noteable,
      equipmentType = data.equipmentType,
      infobox = key
    )

  /** The icons that changed, for every item whose new icons are being accepted: new
    * items, moved ones, accepted modifications, and items whose icons alone changed.
    */
  private def imagesToCopy(
    changeset: ItemChangeset,
    addedByKey: Map[InfoboxKey, ItemData],
    idsForAdded: Map[InfoboxKey, Item.ID],
    mappings: Map[InfoboxKey, Item.ID],
    decisions: ReviewDecisions
  ): List[ImageCopy] = {
    val added =
      idsForAdded.toList.flatMap((key, id) =>
        addedByKey.get(key).map(data => ImageCopy(key, id, data.images))
      )

    val modified =
      changeset
        .modified
        .filterNot(change => decisions.rejectedModifications.contains(change.key))
        .flatMap(change =>
          mappings.get(change.key).map(ImageCopy(change.key, _, change.updated.images))
        )

    // Few in a normal scrape. Icons are compared by the picture rather than the bytes, so
    // only a genuine redraw lands here.
    val reimaged =
      changeset
        .reimaged
        .flatMap((key, images) => mappings.get(key).map(ImageCopy(key, _, images)))

    (added ++ modified ++ reimaged).sortBy(_.to: Int)
  }

  /** The items whose icons nothing shows any more. A plan shows a merged item as the one it
    * became, but one that has gone as it was. */
  private def mergedIDs(decisions: ReviewDecisions, idMap: IDMap): List[Item.ID] =
    decisions
      .removals
      .toList
      .collect { case (key, Some(Removal.MergedInto(_))) => idMap.get(key) }
      .flatten
      .sortBy(id => id: Int)

  /** Adds what this review retires to what was retired before. Earlier merges into an item that is
    * now merged itself are pointed at the item it became. */
  private def retire(
    retired: Map[Item.ID, Retirement],
    decisions: ReviewDecisions,
    idMap: IDMap,
    accepted: Map[InfoboxKey, ItemData]
  ): Map[Item.ID, Retirement] = {
    val retiring =
      decisions.removals.toList.flatMap {
        case (key, Some(Removal.MergedInto(target))) =>
          idMap.get(key).map(_ -> Retirement.MergedInto(target))
        case (key, Some(Removal.Gone)) =>
          idMap.get(key).zip(accepted.get(key)).map((id, data) => id -> Retirement.Gone(key, data))
        case _ =>
          None
      }.toMap

    val repointed =
      retired.view.mapValues {
        case merge @ Retirement.MergedInto(target) =>
          retiring.get(target) match {
            case Some(onwards: Retirement.MergedInto) => onwards
            case _ => merge
          }
        case gone => gone
      }.toMap

    repointed ++ retiring
  }
}
