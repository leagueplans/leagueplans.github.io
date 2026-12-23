package com.leagueplans.ui.model.player.item

/** Stacks that are the same and next to each other in a place, such as the logs in an inventory.
  * A plan can add billions of an item that doesn't stack, which is far too many to list, so they're
  * counted together, and only the ones that are shown get listed.
  *
  * @param first the index of the first of them among all of the place's stacks
  */
final case class StackRun(stack: ItemStack, first: Long, count: Int) {
  private def until: Long =
    first + count
}

object StackRun {
  /** Lists the stacks one by one, each with its index, starting from an index. They're made as
    * they're asked for, so stop the iterator at as many as are needed. */
  def listFrom(runs: List[StackRun], index: Long): Iterator[(ItemStack, Long)] =
    runs.iterator.flatMap(run =>
      Iterator.iterate(run.first.max(index))(_ + 1).takeWhile(_ < run.until).map(run.stack -> _)
    )

  /** How many stacks there are, starting from an index */
  def countFrom(runs: List[StackRun], index: Long): Int =
    runs.map(run => (run.until - run.first.max(index)).max(0)).sum.min(Int.MaxValue).toInt
}
