package com.leagueplans.scrapeapplier.items

import com.leagueplans.common.model.{InfoboxKey, ItemChangeset, ItemData}
import com.leagueplans.scrapeapplier.items.ReviewDecisions.Removal

object AutomaticReview {
  /** An addition that could be a removal nobody has settled, an item that was withheld, or one whose
    * page was reused, or that may not be wanted at all, as a request failed.
    *
    * @param resembles the items that it could be
    */
  final case class HeldBackAddition(key: InfoboxKey, item: ItemData, resembles: List[InfoboxKey])

  def from(changeset: ItemChangeset, baseline: Vector[(InfoboxKey, ItemData)]): AutomaticReview = {
    val moves = findMoves(changeset, baseline)
    val claimed = moves.values.toSet
    val kept = changeset.removed.filterNot((key, _) => moves.contains(key))
    val candidates = MoveCandidates.from(changeset.copy(removed = kept))
    val formerHolders = findReusedGameIDs(changeset, claimed)
    val unreadableNames = changeset.unreadablePages.map(_.name).toSet
    val (heldBackModifications, acceptedModifications) =
      changeset.modified.partition(change =>
        gameIDChanged(change) && (
          (change.original.gameID ++ change.updated.gameID).exists(formerHolders.contains) ||
            // The page that took its old game ID may be one that was never fetched, or couldn't be read.
            // Some pages can never be read, so it takes one with the item's old name.
            (change.original.gameID.nonEmpty &&
              (changeset.failedRequests.nonEmpty || unreadableNames.contains(change.original.name)))
        )
      )

    // The scraper leaves out some of the wiki's pages, such as those for parts of the game's
    // interface, going by lists that it requests. If one of those requests failed, those pages
    // are among the additions, and an ID can't be taken back once it's given.
    val heldBackAdditions =
      changeset
        .added
        .filterNot((key, _) => claimed.contains(key))
        .map { (key, item) =>
          val reused = item.gameID.flatMap(formerHolders.get).getOrElse(List.empty)
          HeldBackAddition(
            key,
            item,
            (candidates.forAddition(key, item).map(_.key) ++ reused).distinct
          )
        }
        .filter(held => held.resembles.nonEmpty || changeset.failedRequests.nonEmpty)

    val heldBackAdditionKeys = heldBackAdditions.map(_.key).toSet

    AutomaticReview(
      changeset.copy(
        added = changeset.added.filterNot((key, _) => heldBackAdditionKeys.contains(key)),
        modified = acceptedModifications
      ),
      ReviewDecisions(
        removals =
          changeset
            .removed
            .map((key, _) => key -> Some(moves.get(key).fold(Removal.Retained)(Removal.MovedTo(_))))
            .toMap,
        rejectedModifications = Set.empty
      ),
      kept,
      heldBackAdditions,
      heldBackModifications
    )
  }

  /** The game IDs that one item lost and another gained, each with the items that lost it.
    *
    * The likeliest cause is a page that was reused. Say the bucket's page becomes the chisel's, and
    * the bucket gets a page of its own. The scrape reports that as a change to the bucket, and
    * accepting it would turn the bucket into a chisel in every saved plan. A game ID that's only
    * corrected isn't one of these, as no other item takes the old one.
    *
    * @param claimed the additions known to be page moves, which already had their game IDs
    */
  private def findReusedGameIDs(
    changeset: ItemChangeset,
    claimed: Set[InfoboxKey]
  ): Map[Int, List[InfoboxKey]] = {
    val changed = changeset.modified.filter(gameIDChanged)
    // An item whose page couldn't be read may have lost its game ID too
    val lost =
      byGameID(
        changeset.removed ++ changeset.withheld ++ changed.map(change => change.key -> change.original)
      )
    val gainedByChanges = byGameID(changed.map(change => change.key -> change.updated)).keySet
    val gainedByAdditions =
      byGameID(changeset.added.filterNot((key, _) => claimed.contains(key))).keySet

    // Where only an addition has the game ID of a removed or withheld item, the candidates for the
    // addition cover it
    val lostByChanges = byGameID(changed.map(change => change.key -> change.original)).keySet
    lost.view.filterKeys(id =>
      gainedByChanges.contains(id) || (gainedByAdditions.contains(id) && lostByChanges.contains(id))
    ).toMap
  }

  private def gameIDChanged(change: ItemChangeset.Modified): Boolean =
    change.original.gameID != change.updated.gameID

  /** The removals that are certain to be page moves, each with the addition it became.
    *
    * A game ID alone doesn't identify an item, as the wiki gives some of them to several: the
    * steps of a clue scroll, for example. So it only counts when exactly one item with it was
    * removed, exactly one was added, and nothing that stayed has it, or had it before.
    */
  private def findMoves(
    changeset: ItemChangeset,
    baseline: Vector[(InfoboxKey, ItemData)]
  ): Map[InfoboxKey, InfoboxKey] =
    // After a failed request, a removal may be a page that was never fetched, rather than one
    // that has gone. Its ID mustn't be given away.
    if (changeset.failedRequests.nonEmpty)
      Map.empty
    else {
      val removed = byGameID(changeset.removed)
      val added = byGameID(changeset.added)
      val removedKeys = changeset.removed.map(_._1).toSet
      val stayed =
        byGameID(
          baseline.filterNot((key, _) => removedKeys.contains(key)) ++
            changeset.modified.flatMap(change =>
              List(change.key -> change.original, change.key -> change.updated)
            )
        ).keySet

      (removed -- stayed).toList.flatMap((gameID, from) =>
        (from, added.getOrElse(gameID, List.empty)) match {
          case (List(from), List(to)) => Some(from -> to)
          case _ => None
        }
      ).toMap
    }

  private def byGameID(items: Iterable[(InfoboxKey, ItemData)]): Map[Int, List[InfoboxKey]] =
    items
      .toList
      .flatMap((key, item) => item.gameID.map(_ -> key))
      .groupMap(_._1)(_._2)
}

/** The answers to a review that are safe to give without a person, and what was left for one.
  *
  * Most additions and modifications are accepted, as they are by default in the review tool. A
  * removal is only ever answered as a page move, and only when there's no doubt about it.
  * Nothing is retired: every other removal is [[kept]] as it was, so the next scrape reports
  * it again.
  *
  * [[heldBackAdditions]] are additions that could be one of the kept removals under a new page,
  * one of the withheld items, whose own pages couldn't be read, or an item whose page was reused.
  * They'd otherwise get an ID of their own, leaving one item with two. After a failed request,
  * every addition but a page move is held back, as it may be a page that the scraper would have
  * left out.
  *
  * [[heldBackModifications]] are modifications where a game ID passed from one item to another, so
  * the page may now be for a different item, or could have, after a failed request or when a page
  * with the item's old name couldn't be read. Accepting one could change what an ID in a saved plan
  * means.
  *
  * Both are left out of [[changeset]], which is the one to apply, so the next scrape reports them
  * again too.
  */
final case class AutomaticReview(
  changeset: ItemChangeset,
  decisions: ReviewDecisions,
  kept: List[(InfoboxKey, ItemData)],
  heldBackAdditions: List[AutomaticReview.HeldBackAddition],
  heldBackModifications: List[ItemChangeset.Modified]
) {
  /** What's left for a person, as a changeset of its own to review once this one is applied. */
  def remaining: ItemChangeset =
    changeset.copy(
      added = heldBackAdditions.map(held => held.key -> held.item),
      removed = kept,
      modified = heldBackModifications,
      reimaged = List.empty
    )
}
