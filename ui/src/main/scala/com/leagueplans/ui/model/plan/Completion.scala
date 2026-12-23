package com.leagueplans.ui.model.plan

import com.leagueplans.ui.model.common.forest.Forest

object Completion {
  val none: Completion = Completion(ticked = Set.empty, last = None)

  /** Whether the step can be ticked: a step without substeps, or a repeated step, which is ticked along
    * with its substeps as one. Nothing inside a repeated step can be, as one tick can't say which
    * repetition it's for. */
  def isTickable(id: Step.ID, forest: Forest[Step.ID, Step]): Boolean =
    forest.nodes.get(id).exists(endsAt(_, forest)) && !forest.ancestors(id).exists(isRepeated(_, forest))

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
  * @param last the step that was last ticked, or last asked for, if that was a step whose substeps were
  *             ticked
  */
final case class Completion(ticked: Set[Step.ID], last: Option[Step.ID]) {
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
    tickableIn(id, forest) match {
      case Nil => this
      case steps => Completion(ticked ++ steps, last = Some(id))
    }

  /** Clears everything in the step that can be ticked, and nothing else */
  def untick(id: Step.ID, forest: Forest[Step.ID, Step]): Completion =
    tickableIn(id, forest) match {
      case Nil => this
      case steps => Completion(ticked -- steps, last.filterNot(isWithin(_, id, forest)))
    }

  /** Ticks everything before the step in the plan, and the step with its substeps. A repeated step comes
    * before the steps inside it, so it's ticked if the step is one of those. */
  def tickUpTo(id: Step.ID, forest: Forest[Step.ID, Step]): Completion =
    if (!forest.nodes.contains(id)) this
    else {
      val before = forest.toList.takeWhile(_ != id).toSet
      val steps = Completion.tickable(forest.roots, forest).filter(step => before.contains(step) || isWithin(step, id, forest))
      Completion(ticked ++ steps, last = Some(id))
    }

  /** The first step to do after the given one, in plan order. If there's nothing left after it, or it
    * isn't in the plan, it's the first in the plan. */
  def next(after: Option[Step.ID], forest: Forest[Step.ID, Step]): Option[Step.ID] = {
    val toDo = Completion.tickable(forest.roots, forest).filterNot(ticked.contains)
    val following = after.fold(Set.empty[Step.ID])(id => forest.toList.dropWhile(_ != id).drop(1).toSet)
    toDo.find(following.contains).orElse(toDo.headOption)
  }

  private def tickableIn(id: Step.ID, forest: Forest[Step.ID, Step]): List[Step.ID] =
    if (forest.ancestors(id).exists(Completion.isRepeated(_, forest))) List.empty
    else Completion.tickable(List(id), forest)

  private def isWithin(id: Step.ID, outer: Step.ID, forest: Forest[Step.ID, Step]): Boolean =
    id == outer || forest.ancestors(id).contains(outer)
}
