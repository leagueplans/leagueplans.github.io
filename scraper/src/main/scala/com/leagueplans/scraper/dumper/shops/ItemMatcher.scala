package com.leagueplans.scraper.dumper.shops

import com.leagueplans.common.model.{AcceptedItems, Item}
import com.leagueplans.scraper.wiki.model.ResolvedTitle
import io.circe.{Decoder, HCursor}

object ItemMatcher {
  /** A row of `Bucket:Infobox_item`, which is one version of an item's infobox.
    *
    * @param fullName the page, with what Bucket calls the version after a `#`
    * @param anchor the version's name, which our items' [[com.leagueplans.common.model.InfoboxKey]]s hold
    * @param isDefault whether the page shows this version first
    */
  final case class Infobox(
    page: String,
    fullName: String,
    anchor: Option[String],
    isDefault: Boolean,
    value: Option[Int],
    gameIDs: Set[Int]
  ) {
    /** What Bucket calls the version, which can be worded differently from the [[anchor]] */
    def shortName: Option[String] =
      fullName.split("#", 2).lift(1)
  }

  object Infobox {
    /** The columns that a query has to select */
    val columns: List[String] =
      List("page_name", "page_name_sub", "version_anchor", "default_version", "value", "item_id")

    given Decoder[Infobox] =
      (c: HCursor) =>
        for {
          page <- c.get[String]("page_name")
          fullName <- c.get[Option[String]]("page_name_sub")
          anchor <- c.get[Option[String]]("version_anchor")
          value <- c.get[Option[Int]]("value")
          gameIDs <- c.get[Option[List[String]]]("item_id")
        } yield Infobox(
          page,
          fullName.getOrElse(page),
          anchor.filter(_.nonEmpty),
          // Bucket leaves out a boolean that's false, and gives an empty string for one that's true
          c.downField("default_version").succeeded,
          value,
          gameIDs.toSet.flatten.flatMap(_.toIntOption)
        )
  }

  /** @param infobox the [[Infobox.fullName]] of the infobox that the item was matched through */
  final case class Match(item: Item.ID, value: Int, infobox: String)

  def apply(
    resolved: Map[String, ResolvedTitle],
    infoboxes: List[Infobox],
    accepted: AcceptedItems
  ): ItemMatcher =
    new ItemMatcher(
      resolved,
      infoboxes.groupBy(_.page),
      accepted
        .items
        .map((key, id, data) => Candidate(id, data.gameID, key.version, key.pageID))
        .groupBy(_.pageID)
    )

  private final case class Candidate(id: Item.ID, gameID: Option[Int], version: List[String], pageID: Int)
}

/** Matches the names that shops give items with the accepted items.
  *
  * @param resolved where each name leads, without what follows a `#`
  */
final class ItemMatcher private (
  resolved: Map[String, ResolvedTitle],
  infoboxes: Map[String, List[ItemMatcher.Infobox]],
  accepted: Map[Int, Vector[ItemMatcher.Candidate]]
) {
  import ItemMatcher.*

  /** A name says which version of an item it means after a `#`, or by being a redirect to that part
    * of the page: `Attack potion(3)` leads to `Attack potion#3 dose`. If it doesn't say, it means
    * the version that the page shows first. */
  def find(name: String): Option[Match] = {
    val (title, ownFragment) = name.split("#", 2) match {
      case Array(title, fragment) if fragment.nonEmpty => (title, Some(fragment))
      case _ => (name.stripSuffix("#"), None)
    }

    for {
      target <- resolved.get(title)
      pageID <- target.pageID
      infobox <- choose(infoboxes.getOrElse(target.title, List.empty), ownFragment.orElse(target.fragment))
      item <- candidate(accepted.getOrElse(pageID, Vector.empty), infobox)
    } yield Match(item, infobox.value.getOrElse(0), infobox.fullName)
  }

  private def choose(versions: List[Infobox], fragment: Option[String]): Option[Infobox] = {
    val named = fragment.toList.flatMap { raw =>
      val wanted = raw.replace('_', ' ').trim
      versions.filter(version => (version.anchor ++ version.shortName).exists(_.equalsIgnoreCase(wanted)))
    }

    // Something that isn't a version can still follow the #, such as a heading on the page
    named.headOption
      .orElse(versions.find(_.isDefault))
      .orElse(Option.when(versions.sizeIs == 1)(versions.head))
  }

  private def candidate(items: Vector[Candidate], infobox: Infobox): Option[Item.ID] = {
    val byVersion = items.filter(item => infobox.anchor.exists(anchor => item.version == List(anchor)))
    val byGameID = items.filter(_.gameID.exists(infobox.gameIDs.contains))

    // If the page has several versions, and we only have an item for another one, that's not what the
    // shop sells. So only fall back to the page's one item if the page doesn't have versions.
    val onPage = if (infobox.anchor.isEmpty) items else Vector.empty

    List(byVersion, byGameID, onPage).collectFirst { case Vector(only) => only.id }
  }
}
