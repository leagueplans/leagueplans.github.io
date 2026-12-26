package com.leagueplans.ui.projection.calculation.loops

import com.leagueplans.common.model.Item
import com.leagueplans.ui.model.plan.StopCondition
import com.leagueplans.ui.model.player.Cache
import com.leagueplans.ui.projection.calculation.loops.LoopTally.Issue
import com.leagueplans.ui.projection.model.{LoopPasses, LoopProblem}
import com.leagueplans.uicommon.utils.scala.IntOps.{ordinal, withCommas}

/** The problems a step that repeats until a condition is met can have */
object LoopMessages {
  /** A message for an issue, and the places it happened, if the message doesn't name a repetition */
  private final case class Found[ID](message: String, places: Option[LoopTally.Places[ID]], conditions: List[StopCondition])

  /** Sums up a step's passes, with one problem for each different thing that went wrong.
    *
    * A step inside others that repeat can go wrong on any of their repetitions, so its problems
    * don't name a repetition. They say where they happened instead. A step that isn't names the
    * repetition a problem happened on.
    *
    * @param step the step's description
    * @param repeating the description of a step that this one is part of, if that step repeats
    */
  def summarise[ID](
    tally: LoopTally[ID],
    condition: StopCondition,
    step: String,
    repeating: ID => Option[String],
    cache: Cache
  ): LoopPasses = {
    // A step is passed once for each repetition of the steps around it
    val nested = tally.count > 1 || tally.first.exists((_, path) => path.exists((id, _) => repeating(id).nonEmpty))
    val found =
      if (nested)
        tally.issues.toList.map { case (issue, places) =>
          val (message, conditions) = describe(issue, condition, cache.items)
          Found(message, Some(places), conditions)
        }
      else
        tally.first.toList.flatMap((run, _) => LoopTally.issuesOf(run)).map { (issue, maybeRep) =>
          val (message, conditions) = describe(issue, condition, cache.items, maybeRep)
          Found(message, None, conditions)
        }

    def describePlace(place: LoopTally.Place[ID]): String =
      (place.path.flatMap((id, rep) => repeating(id).map((_, rep))) ++ place.rep.map((step, _)))
        .map((name, rep) => s"$name (${rep.ordinal} time)")
        .mkString(" › ")

    val messages = found.map(_.message).distinct
    val problems =
      messages.take(LoopTally.issueLimit).map { message =>
        val same = found.filter(_.message == message)
        val places = same.flatMap(_.places)
        LoopProblem(
          message,
          places.flatMap(_.first).sortBy(place => (place.pass, place.rep)).take(LoopTally.placeLimit).map(describePlace),
          places.map(_.count).sum,
          same.flatMap(_.conditions).distinct
        )
      }

    LoopPasses(
      count = tally.count,
      fewest = tally.fewest,
      most = tally.most,
      first = tally.first.toList.map((run, _) => run.copy(passedOn = run.passedOn.take(LoopTally.issueLimit))),
      problems = missingItems(condition, cache) ++ problems,
      hasMoreProblems = messages.size > LoopTally.issueLimit || (nested && tally.hasMoreIssues)
    )
  }

  /** One problem for each different thing that's wrong with the items the conditions count */
  private def missingItems(condition: StopCondition, cache: Cache): List[LoopProblem] = {
    val missing = StopConditions.leaves(condition).collect { case count: StopCondition.ItemCount => count }.flatMap(count =>
      cache.problemWith(count.item).map((_, count))
    )
    missing.map(_._1).distinct.map(message =>
      LoopProblem(message, List.empty, places = 0, missing.collect { case (`message`, count) => count }.distinct)
    )
  }

  /** An issue in words, and the conditions at fault
    *
    * @param rep the step's own repetition that it happened on, for the message to name
    */
  private def describe(
    issue: Issue,
    condition: StopCondition,
    items: Item.ID => Item,
    rep: Option[Int] = None
  ): (String, List[StopCondition]) =
    issue match {
      case Issue.AlreadyMet(met) =>
        val leaves = met.collect { case leaf: StopConditions.Leaf => StopConditions.describeAlreadyMet(leaf, items) }
        (s"${capitalise(if (leaves.isEmpty) "its condition is already met" else leaves.mkString(" and "))}, so this step doesn't run", met)
      case Issue.TooSlow(estimate, reps) =>
        (s"At this rate, this step would need to run about ${String.format("%,d", estimate)} times, so it ${runs(reps)}", List.empty)
      case Issue.ReachedCap(cap) =>
        (s"This step stops at the limit of ${cap.withCommas} times", List.empty)
      case Issue.NoProgress =>
        // Only a lone condition is known to be the one that gets no closer
        StopConditions.leaves(condition) match {
          case List(leaf) => (s"Running this step again doesn't bring ${StopConditions.describeApproach(leaf, items)}", List(leaf))
          case _ => ("Running this step again doesn't bring this step closer to stopping", List.empty)
        }
      case Issue.WentPast(conditions) =>
        val passing = capitalise(
          conditions.collect { case leaf: StopConditions.Leaf => StopConditions.describeStoppingBefore(leaf, items) }.mkString(" and ")
        )
        (s"$passing ${rep.fold("before this step stops")(n => s"the ${n.ordinal} time this step runs")}", conditions)
    }

  private def runs(reps: Int): String =
    if (reps == 1) "runs once" else s"stops after running ${reps.withCommas} times"

  private def capitalise(text: String): String =
    text.headOption.fold(text)(first => s"${first.toUpper}${text.tail}")
}
