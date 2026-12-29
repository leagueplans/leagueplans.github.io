package com.leagueplans.common.model

import cats.data.NonEmptyList
import io.circe.Codec
import io.circe.generic.semiauto.deriveCodec

object ItemChangeset {
  object Modified {
    given Codec[Modified] = deriveCodec
  }

  final case class Modified(key: InfoboxKey, original: ItemData, updated: ItemData)

  object UnreadablePage {
    given Codec[UnreadablePage] = deriveCodec
  }

  final case class UnreadablePage(id: Int, name: String)

  given Codec[ItemChangeset] = deriveCodec

  val empty: ItemChangeset =
    ItemChangeset(List.empty, List.empty, List.empty, List.empty, List.empty, List.empty, List.empty)

  /** The directory an item's icons are dumped under alongside its changeset, relative to
    * the dump's images root.
    *
    * Lives here rather than in the scraper so that the dumper writing the icons and the
    * review tool reading them cannot disagree about where they are.
    */
  def imageDirectory(key: InfoboxKey): String =
    if (key.version.isEmpty)
      key.pageID.toString
    else
      s"${key.pageID}/${key.version.mkString("/")}"
}

/** The difference between the previously accepted item data and a fresh scrape.
  *
  * [[modified]] and [[reimaged]] are separated by volume rather than by importance. A
  * changed icon is often worth seeing — it can explain why an item's data changed at the
  * same time — but the two arrive in wildly different quantities. A scrape that alters the
  * way images are produced reimages the entire catalogue at once, which would leave a
  * handful of genuine data changes buried among thousands of entries. Keeping them apart
  * means the reviewer can still look at the icons without having to find the data changes
  * inside them.
  *
  * [[reimaged]] carries only the item's images, not the item. Both versions of an icon are
  * already on disk — the accepted one in the UI's assets, the new one in the scrape's dump
  * — so there is no need to describe them. The images themselves are still needed: without
  * them the accepted data could never record the new hashes, and every later scrape would
  * report the same items as reimaged again.
  *
  * [[withheld]] are accepted items missing from the scrape because their page failed to
  * parse. The page was fetched, so it still exists, and the item is left as accepted
  * rather than offered as a removal. The next scrape that reads the page reports it as
  * normal.
  *
  * [[unreadablePages]] are the pages that failed to parse and hold no accepted item. One may be
  * the new page of an item whose old page is now for something else, which its name can show.
  *
  * [[failedRequests]] are requests the scrape could not complete. Unlike a page failure, a
  * failed request cannot be traced to the pages it would have returned, so any of the
  * removals may be pages that were simply never fetched.
  */
final case class ItemChangeset(
  added: List[(InfoboxKey, ItemData)],
  removed: List[(InfoboxKey, ItemData)],
  modified: List[ItemChangeset.Modified],
  reimaged: List[(InfoboxKey, NonEmptyList[ItemData.Image])],
  withheld: List[(InfoboxKey, ItemData)],
  unreadablePages: List[ItemChangeset.UnreadablePage],
  failedRequests: List[String]
) {
  /** The reimaged items whose icons now show a different picture.
    *
    * The rest were re-uploaded to the wiki unchanged, which alters only the wiki's digest of
    * the file. They still have to be applied, so that the accepted data records the new
    * digest and later scrapes can skip downloading those icons, but there is nothing in
    * them to look at.
    */
  def redrawn(baseline: Map[InfoboxKey, ItemData]): List[(InfoboxKey, NonEmptyList[ItemData.Image])] =
    reimaged.filterNot((key, images) =>
      baseline.get(key).exists(accepted =>
        accepted.images.toList.map(_.picture).toSet == images.toList.map(_.picture).toSet
      )
    )

  /** Whether there is anything to review. Withheld items, unreadable pages, and failed
    * requests are not changes, only reasons the changes may be incomplete.
    */
  def isEmpty: Boolean =
    added.isEmpty && removed.isEmpty && modified.isEmpty && reimaged.isEmpty

  /** Ordered by name, so the versions of an item and families of similar items sit
    * together for review, and two changesets can be compared line by line. Reimaged entries
    * carry no name and are ordered by key.
    */
  def sorted: ItemChangeset =
    ItemChangeset(
      added.sortBy((key, item) => (item.name, key)),
      removed.sortBy((key, item) => (item.name, key)),
      modified.sortBy(change => (change.updated.name, change.key)),
      reimaged.sortBy(_._1),
      withheld.sortBy((key, item) => (item.name, key)),
      unreadablePages.sortBy(page => (page.name, page.id)),
      failedRequests.sorted
    )
}
