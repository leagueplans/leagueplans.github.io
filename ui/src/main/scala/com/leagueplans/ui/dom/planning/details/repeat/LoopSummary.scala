package com.leagueplans.ui.dom.planning.details.repeat

import com.leagueplans.common.model.Item
import com.leagueplans.ui.model.plan.{Repetitions, StopCondition}
import com.leagueplans.ui.projection.calculation.loops.StopConditions
import com.leagueplans.ui.projection.model.{LoopPasses, LoopProblem, LoopRun, StepLoop}
import com.leagueplans.uicommon.utils.scala.IntOps.withCommas

/** Words for how a step that repeats until a condition is met played out, for its badge in the plan
  * and the result under its conditions */
object LoopSummary {
  enum Result {
    /** The loop ended as asked, such as "Stops after running 412 times" */
    case Stops(text: String)
    /** What went wrong, as the step's problems say it
      *
      * @param hasMore whether there are too many problems to list them all */
    case Problems(problems: List[LoopProblem], hasMore: Boolean)
  }

  /** How many times the step ran, such as "412", or "21–27" when that differs between the times the plan reaches this step */
  def count(passes: LoopPasses): String =
    if (passes.fewest == passes.most) passes.most.withCommas
    else s"${passes.fewest.withCommas}–${passes.most.withCommas}"

  /** Such as "Runs 412 times, until Hunter reaches level 60", or what stopped the step if it wasn't that */
  def tooltip(condition: StopCondition, passes: Option[LoopPasses], items: Item.ID => Item): String = {
    val until = StopConditions.describe(condition, items)
    passes match {
      case None => s"Repeats until $until. Working out how many times that takes…"
      case Some(passes) if passes.count > 1 =>
        s"Runs ${ran(passes)} each time the plan reaches this step, ${if (passes.alwaysMet) "until" else "though it repeats until"} $until"
      case Some(passes) if passes.most == 0 => s"Doesn't run, though it repeats until $until"
      case Some(passes) =>
        val ending = passes.first.headOption.map(_.outcome) match {
          case Some(LoopRun.Outcome.StoppedBefore(passing)) => s"stopping before ${describeStoppingBefore(passing, items)}"
          case Some(LoopRun.Outcome.ReachedMax(_)) => s"its limit, though it repeats until $until"
          case _ if passes.alwaysMet => s"until $until"
          case _ => s"though it repeats until $until"
        }
        s"Runs ${times(passes.most)}, $ending"
    }
  }

  def result(loop: StepLoop, items: Item.ID => Item): Result =
    if (loop.passes.problems.isEmpty) Result.Stops(stops(loop.passes, loop.repetitions, items))
    else Result.Problems(loop.passes.problems, loop.passes.hasMoreProblems)

  private def stops(passes: LoopPasses, repetitions: Repetitions, items: Item.ID => Item): String =
    passes.first match {
      case List(run) if run.reps == 0 =>
        "Doesn't run"
      case List(run) =>
        run.outcome match {
          case LoopRun.Outcome.Met(met) if stopsForAnyOfSeveral(repetitions) =>
            // With any of several, the result names the ones that stopped it
            val named = met.collect { case leaf: StopConditions.Leaf => StopConditions.describeLeaf(leaf, items) }
            val first = if (named.size == 1) " first" else ""
            s"Stops after running ${times(run.reps)}: ${named.mkString(" and ")}$first"
          case LoopRun.Outcome.StoppedBefore(passing) =>
            s"Stops after running ${times(run.reps)}, before ${describeStoppingBefore(passing, items)}"
          case LoopRun.Outcome.ReachedMax(max) =>
            s"Stops at its limit of ${max.withCommas} ${if (max == 1) "time" else "times"}"
          case _ =>
            s"Stops after running ${times(run.reps)}"
        }
      case Nil =>
        "Doesn't run"
      case all if all.size == passes.count && all.forall(_.reps == 1) =>
        s"Runs once, on the ${passes.count} times the plan reaches this step"
      case all if all.size == passes.count =>
        val counts = all.map(_.reps.withCommas)
        s"Runs ${counts.init.mkString(", ")} and ${counts.last} times, on the ${passes.count} times the plan reaches this step"
      case _ =>
        s"Runs ${ran(passes)}, on each of the ${passes.count.withCommas} times the plan reaches this step"
    }

  private def describeStoppingBefore(passing: List[StopCondition], items: Item.ID => Item): String =
    passing.collect { case leaf: StopConditions.Leaf => StopConditions.describeStoppingBefore(leaf, items) }.mkString(" and ")

  private def stopsForAnyOfSeveral(repetitions: Repetitions): Boolean =
    repetitions match {
      case Repetitions.Until(condition, _) =>
        StopConditions.leaves(condition).size > 1 && StopConditions.sufficientLeaves(condition).nonEmpty
      case Repetitions.Fixed(_) => false
    }

  /** Such as "412 times", or "once" when every time the plan reaches the step it runs once */
  private def ran(passes: LoopPasses): String =
    if (count(passes) == "1") "once" else s"${count(passes)} times"

  private def times(n: Int): String =
    if (n == 1) "once" else s"${n.withCommas} times"
}
