package com.leagueplans.ui.dom.planning.details.repeat

import com.leagueplans.ui.model.plan.Step
import com.leagueplans.ui.projection.calculation.loops.StopConditions.Leaf
import com.raquo.airstream.core.Signal
import com.raquo.airstream.state.Var

import scala.collection.mutable

object ConditionEntries {
  /** A condition with a row to edit it
    *
    * @param id tells the row apart, and stays the same as a draft is saved, wherever it moves to
    * @param index where it is among the plan's conditions, or None if it's a draft
    */
  final case class Entry(step: Step.ID, id: Int, condition: Leaf, index: Option[Int])

  /** A condition that isn't in the plan yet
    *
    * @param savedAfter once it's being saved, how many conditions the plan had before it. It's left out
    *                   as soon as the plan has more, so that its row is never missing in between.
    */
  private final case class Draft(id: Int, condition: Leaf, savedAfter: Option[Int] = None)
}

/** The conditions that the repeat row lists: the plan's, and the drafts that wait for a number.
  *
  * The plan's conditions have no IDs of their own, so this gives each an ID, which goes with the
  * condition from being a draft to being saved, and as others are removed.
  *
  * They're listed in the order that they were given IDs, which is usually the plan's, then the drafts'.
  * A draft that's saved before one above it goes ahead of that one in the plan, but its row stays where
  * it is, as a browser takes the focus from a box that's moved.
  *
  * Only one step has drafts at a time: adding one to another step drops them.
  */
final class ConditionEntries {
  import ConditionEntries.{Draft, Entry}

  private val drafts = Var(Option.empty[(Step.ID, List[Draft])])
  private val savedIDs = mutable.Map.empty[Step.ID, List[Int]]
  private var lastID = 0

  /** @param saved the conditions that the plan has for the step, in the plan's order */
  def of(step: Signal[Step.ID], saved: Signal[List[Leaf]]): Signal[List[Entry]] =
    Signal.combine(step, saved, drafts.signal).map { (step, saved, drafts) =>
      val inPlan = saved.zip(idsOf(step, saved.size)).zipWithIndex.map { case ((condition, id), index) =>
        Entry(step, id, condition, Some(index))
      }
      val waiting = drafts.filter(_._1 == step).fold(List.empty)(_._2)
        .filterNot(_.savedAfter.exists(_ < saved.size))
        .map(draft => Entry(step, draft.id, draft.condition, index = None))
      (inPlan ++ waiting).sortBy(_.id)
    }

  def addDraft(step: Step.ID, condition: Leaf): Unit = {
    val draft = Draft(newID(), condition)
    editDrafts(step)(_ :+ draft)
  }

  def changeDraft(step: Step.ID, id: Int, condition: Leaf): Unit =
    editDrafts(step)(_.map(draft => if (draft.id == id) draft.copy(condition = condition) else draft))

  def removeDraft(step: Step.ID, id: Int): Unit =
    editDrafts(step)(_.filterNot(_.id == id))

  def clearDrafts(): Unit =
    drafts.set(None)

  /** Turns a draft into the last of the plan's conditions
    *
    * @param saved how many conditions the plan has for the step so far
    * @param addToPlan adds the condition to the end of them
    */
  def saveDraft(step: Step.ID, id: Int, condition: Leaf, saved: Int)(addToPlan: => Unit): Unit = {
    savedIDs.update(step, idsOf(step, saved) :+ id)
    editDrafts(step)(_.map(draft =>
      if (draft.id == id) draft.copy(condition = condition, savedAfter = Some(saved)) else draft
    ))
    addToPlan
    removeDraft(step, id)
  }

  /** Takes note that one of the plan's conditions is about to be removed, so that those after it keep their IDs */
  def removeSaved(step: Step.ID, index: Int): Unit =
    savedIDs.updateWith(step)(_.map(_.patch(index, Nil, 1))): Unit

  /** The IDs of the step's first conditions in the plan, with new ones for any it didn't have */
  private def idsOf(step: Step.ID, conditions: Int): List[Int] = {
    val known = savedIDs.getOrElse(step, List.empty)
    val all = known ++ List.fill(conditions - known.size)(newID())
    savedIDs.update(step, all)
    all.take(conditions)
  }

  private def newID(): Int = {
    lastID += 1
    lastID
  }

  private def editDrafts(step: Step.ID)(f: List[Draft] => List[Draft]): Unit =
    drafts.update(existing => Some((step, f(existing.filter(_._1 == step).fold(List.empty)(_._2)))))
}
