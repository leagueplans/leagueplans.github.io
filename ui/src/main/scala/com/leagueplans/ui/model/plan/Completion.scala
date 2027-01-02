package com.leagueplans.ui.model.plan

import com.leagueplans.codec.decoding.Decoder
import com.leagueplans.codec.encoding.Encoder
import com.leagueplans.ui.model.common.forest.Forest

object Completion {
  given Encoder[Completion] = Encoder.derived
  given Decoder[Completion] = Decoder.derived

  val none: Completion = Completion(ticked = Set.empty)

  /** Whether the step can be ticked: a step without substeps, or a repeated step, which is ticked along
    * with its substeps as one. Nothing inside a repeated step can be, as one tick can't say which
    * repetition it's for. */
  def isTickable(id: Step.ID, forest: Forest[Step.ID, Step]): Boolean =
    forest.nodes.get(id).exists(endsAt(_, forest)) && !isInsideRepeated(id, forest)

  /** The steps that can be ticked in the given steps and their substeps, in plan order. Steps inside a
    * repeated step aren't recognised as such if that's not among them. */
  private def tickable(from: List[Step.ID], forest: Forest[Step.ID, Step]): List[Step.ID] =
    from.flatMap(id =>
      forest.nodes.get(id).toList.flatMap(step =>
        if (endsAt(step, forest)) List(id) else tickable(forest.toChildren(id), forest)
      )
    )

  /** Whether the step would be ticked as a whole, rather than through its substeps */
  private def endsAt(step: Step, forest: Forest[Step.ID, Step]): Boolean =
    forest.toChildren(step.id).isEmpty || isRepeated(step)

  private def isInsideRepeated(id: Step.ID, forest: Forest[Step.ID, Step]): Boolean =
    forest.ancestors(id).exists(isRepeated(_, forest))

  private def isRepeated(id: Step.ID, forest: Forest[Step.ID, Step]): Boolean =
    forest.nodes.get(id).exists(isRepeated)

  private def isRepeated(step: Step): Boolean =
    step.repetitions != Repetitions.once
}

/** How far a player has got through a plan.
  *
  * Only the steps that can be ticked are, and the rest is worked out from the plan as it is now. So
  * ticks can't contradict each other, however the plan is changed. Those for steps that can't be ticked
  * at the moment, or aren't in the plan, are ignored rather than removed: undoing a deletion brings a
  * step's tick back.
  *
  * Some changes to the plan alter what a step goes by, such as deleting its last substep. Use
  * [[afterEdit]] to keep it as done, or not, as it was.
  */
final case class Completion(ticked: Set[Step.ID]) {
  /** Whether the step is done. For the whole plan, [[done]] is much quicker. */
  def isDone(id: Step.ID, forest: Forest[Step.ID, Step]): Boolean =
    // Ancestors come nearest first, so the last is the outermost
    (id +: forest.ancestors(id)).findLast(Completion.isRepeated(_, forest)) match {
      case Some(outermost) => ticked.contains(outermost)
      case None => forest.nodes.contains(id) && Completion.tickable(List(id), forest).forall(ticked.contains)
    }

  /** Every step that's done, worked out in one pass through the plan */
  def done(forest: Forest[Step.ID, Step]): Set[Step.ID] = {
    val result = Set.newBuilder[Step.ID]

    def addAll(id: Step.ID): Unit = {
      result += id
      forest.toChildren(id).foreach(addAll)
    }

    /** Adds the step and its substeps, where they're done, and gives whether the step is */
    def visit(id: Step.ID): Boolean = {
      val isDone =
        if (Completion.endsAt(forest.nodes(id), forest)) ticked.contains(id)
        // Every substep has to be visited, even once one isn't done
        else forest.toChildren(id).map(visit).forall(identity)

      if (isDone && Completion.isRepeated(id, forest)) addAll(id)
      else if (isDone) result += id
      isDone
    }

    forest.roots.foreach(visit)
    result.result()
  }

  /** Ticks everything in the step that can be ticked. A step inside a repeated step can't be, so this
    * does nothing. */
  def tick(id: Step.ID, forest: Forest[Step.ID, Step]): Completion =
    if (Completion.isInsideRepeated(id, forest)) this
    else Completion(ticked ++ Completion.tickable(List(id), forest))

  /** Clears every tick in the step, and nothing else. That includes those being ignored, which would
    * otherwise count again if the plan changed. A step inside a repeated step can't be unticked, so this
    * does nothing. */
  def untick(id: Step.ID, forest: Forest[Step.ID, Step]): Completion =
    if (!forest.nodes.contains(id) || Completion.isInsideRepeated(id, forest)) this
    else Completion(ticked.filterNot(isWithin(_, id, forest)))

  /** Ticks everything before the step in the plan, and the step with its substeps. A repeated step comes
    * before the steps inside it, so it's ticked if the step is one of those. */
  def tickUpTo(id: Step.ID, forest: Forest[Step.ID, Step]): Completion =
    if (!forest.nodes.contains(id)) this
    else {
      val before = forest.toList.takeWhile(_ != id).toSet
      val steps = Completion.tickable(forest.roots, forest).filter(step => before.contains(step) || isWithin(step, id, forest))
      Completion(ticked ++ steps)
    }

  /** Keeps steps as done, or not, as they were before the plan was edited, where the edit changed what
    * they go by. That's when a step:
    *   - loses its last substep, or starts repeating, and so goes by its own tick
    *   - stops repeating, and so goes by its substeps
    *   - was done as part of a repeated step, and is moved out of it
    *
    * Steps still become done, or not, as steps are added to them and removed from them otherwise. This
    * isn't for undoing an edit, which should put back the ticks from before it. */
  def afterEdit(before: Forest[Step.ID, Step], after: Forest[Step.ID, Step]): Completion = {
    val wasDone = done(before)
    after.nodes.keys.filter(before.nodes.contains).foldLeft(this) { (result, id) =>
      val goesByItself = Completion.endsAt(after.nodes(id), after)
      val startsGoingByItself = goesByItself && !Completion.endsAt(before.nodes(id), before)
      val stopsRepeating = !goesByItself && Completion.isRepeated(id, before)
      def leavesRepeated = Completion.isInsideRepeated(id, before) && !Completion.isInsideRepeated(id, after)

      if (wasDone.contains(id))
        if (startsGoingByItself || stopsRepeating || leavesRepeated) result.tick(id, after) else result
      else if (startsGoingByItself)
        Completion(result.ticked - id)
      else if (stopsRepeating && result.isDone(id, after))
        result.untick(id, after)
      else
        result
    }
  }

  private def isWithin(id: Step.ID, outer: Step.ID, forest: Forest[Step.ID, Step]): Boolean =
    id == outer || forest.ancestors(id).contains(outer)
}
