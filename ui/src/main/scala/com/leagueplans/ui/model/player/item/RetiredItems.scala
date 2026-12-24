package com.leagueplans.ui.model.player.item

import com.leagueplans.common.model.{Item, RetiredItem}
import com.leagueplans.ui.model.common.forest.Forest
import com.leagueplans.ui.model.plan.{ItemsUsed, Step}
import com.leagueplans.ui.model.player.Player

object RetiredItems {
  val none: RetiredItems = RetiredItems(List.empty)

  def apply(retired: Iterable[RetiredItem]): RetiredItems =
    new RetiredItems(
      merged = retired.collect { case RetiredItem.MergedInto(id, into) => id -> into }.toMap,
      gone = retired.collect { case RetiredItem.Gone(item) => item.id -> item }.toMap
    )
}

/** The items that are no longer in the game, whose IDs saved plans may still hold.
  *
  * An item that was merged into another is replaced wherever steps and players come in, so nothing
  * else has to know of it. Changing how it's looked up isn't enough: a player's items are counted by
  * ID, so one item under two IDs would count as two.
  *
  * Nothing is saved for it. IDs are never reused, so this can be done each time a plan is opened, and
  * a step is saved with its new IDs the next time it's edited.
  *
  * An item that's gone keeps its ID, and is shown as it was when it was last seen.
  */
final class RetiredItems private (merged: Map[Item.ID, Item.ID], gone: Map[Item.ID, Item]) {
  /** The item that an ID stands for now, which may be one that's gone */
  def current(id: Item.ID): Item.ID =
    merged.getOrElse(id, id)

  /** What's known of an item that's gone, or that was merged into one */
  def whenLastSeen(id: Item.ID): Option[Item] =
    gone.get(current(id))

  def replaceMerged(steps: Forest[Step.ID, Step]): Forest[Step.ID, Step] =
    if (merged.isEmpty) steps else steps.map((_, step) => replaceMerged(step))

  def replaceMerged(update: Forest.Update[Step.ID, Step]): Forest.Update[Step.ID, Step] =
    update match {
      case Forest.Update.AddNode(id, step) => Forest.Update.AddNode(id, replaceMerged(step))
      case Forest.Update.UpdateData(id, step) => Forest.Update.UpdateData(id, replaceMerged(step))
      case _: (Forest.Update.RemoveNode[Step.ID, Step] | Forest.Update.AddLink[Step.ID, Step] |
        Forest.Update.RemoveLink[Step.ID, Step] | Forest.Update.Reorder[Step.ID, Step]) => update
    }

  def replaceMerged(player: Player): Player =
    player.copy(depositories = player.depositories.view.mapValues(replaceMerged).toMap)

  private def replaceMerged(step: Step): Step =
    ItemsUsed.replace(step)(current)

  private def replaceMerged(depository: Depository): Depository =
    depository.copy(contents =
      depository.contents.toList.groupMapReduce { case ((id, noted), _) => (current(id), noted) }(_._2)(_ + _)
    )
}
