package com.leagueplans.ui.model.common.forest

import com.leagueplans.ui.model.common.History
import com.leagueplans.ui.model.common.forest.Forest.Update

object ForestChange {
  /** The change from one forest to the other, or `None` if there's no difference
    *
    * @param candidates the parts of the forest that may differ
    */
  def between[ID, T](
    before: Forest[ID, T],
    after: Forest[ID, T],
    candidates: Touched[ID]
  ): Option[ForestChange[ID, T]] = {
    val touched = Touched.changed(before, after, candidates)
    Option.when(!touched.isEmpty)(
      ForestChange(touched, Slice.capture(before, touched), Slice.capture(after, touched))
    )
  }
}

/** A change to a forest, which can be undone and redone. `before` and `after` hold the state of the
  * touched parts of the forest either side of the change, and nothing else.
  *
  * Undoing and redoing only work when those parts are exactly as the change left them. Changes made
  * elsewhere in the forest, for example by another tab, are kept.
  */
final case class ForestChange[ID, T](
  touched: Touched[ID],
  before: Slice[ID, T],
  after: Slice[ID, T]
) extends History.Change {
  /** Measured in Node, each touched node or list costs about 20 units, and each ID in a captured list
    * about 1.
    *
    * The nodes' data isn't counted. Data that only the change holds, such as deleted nodes or earlier
    * versions of edited ones, makes it heavier than its weight suggests. */
  lazy val weight: Int =
    20 * (touched.nodes.size + touched.lists.size) +
      (before.lists.valuesIterator ++ after.lists.valuesIterator).map(_.fold(0)(_.size)).sum

  /** The updates that undo the change, or `None` if what it touched has changed since */
  def undo(current: Forest[ID, T]): Option[List[Update[ID, T]]] =
    travel(current, from = after, to = before)

  /** The updates that make the change again, or `None` if what it touched has changed since it was
    * undone */
  def redo(current: Forest[ID, T]): Option[List[Update[ID, T]]] =
    travel(current, from = before, to = after)

  /** The updates that take the touched parts of the current forest from one slice to the other,
    * or `None` if the current forest doesn't match the starting slice */
  private def travel(
    current: Forest[ID, T],
    from: Slice[ID, T],
    to: Slice[ID, T]
  ): Option[List[Update[ID, T]]] =
    for {
      _ <- Option.when(Slice.capture(current, touched) == from)(())
      target = Slice.patch(current, to)
      // The checks below should always pass when the current forest matches the starting slice
      if isConsistent(target)
      updates <- ForestDiff.diff(current, target, touched).toOption
    } yield updates

  private def isConsistent(forest: Forest[ID, T]): Boolean =
    Forest.validated(forest.nodes, forest.toChildren, forest.roots).contains(forest)
}
