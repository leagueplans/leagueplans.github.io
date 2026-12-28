package com.leagueplans.ui.model.common

object History {
  trait Change {
    /** Roughly the memory that the change holds, in units of about 20 bytes */
    def weight: Int
  }

  /** @param maxChanges the most changes to keep
    * @param maxWeight the most total [[Change.weight]] to keep. The most recent change is always kept,
    *                  however heavy it is.
    */
  def empty[C <: Change](maxChanges: Int, maxWeight: Int): History[C] =
    History(List.empty, List.empty, maxChanges, maxWeight)
}

/** The changes that can be undone and redone. This only keeps track of them: whoever holds what was
  * changed does the undoing.
  *
  * @param undoStack most recent first
  * @param redoStack most recently undone first
  */
final case class History[C <: History.Change](
  undoStack: List[C],
  redoStack: List[C],
  maxChanges: Int,
  maxWeight: Int
) {
  /** Clears the redo stack, and drops the oldest changes that exceed the limits */
  def record(change: C): History[C] =
    copy(undoStack = trim(change +: undoStack), redoStack = List.empty)

  private def trim(changes: List[C]): List[C] = {
    val cumulativeWeights = changes.iterator.scanLeft(0L)(_ + _.weight).drop(1)
    val withinBudget = cumulativeWeights.takeWhile(_ <= maxWeight).size
    changes.take(withinBudget.max(1).min(maxChanges))
  }

  /** Once the most recent change has been undone */
  def undone: History[C] =
    copy(undoStack = undoStack.drop(1), redoStack = undoStack.take(1) ++ redoStack)

  /** Once the most recently undone change has been redone */
  def redone: History[C] =
    copy(undoStack = redoStack.take(1) ++ undoStack, redoStack = redoStack.drop(1))

  /** Once the most recent change has turned out not to apply any more */
  def withoutNextUndo: History[C] =
    copy(undoStack = undoStack.drop(1))

  /** Once the most recently undone change has turned out not to apply any more */
  def withoutNextRedo: History[C] =
    copy(redoStack = redoStack.drop(1))
}
