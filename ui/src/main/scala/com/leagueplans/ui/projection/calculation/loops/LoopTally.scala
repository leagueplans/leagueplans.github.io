package com.leagueplans.ui.projection.calculation.loops

import com.leagueplans.ui.model.plan.StopCondition
import com.leagueplans.ui.projection.model.{LoopPasses, LoopRun}

object LoopTally {
  /** The steps that a pass was played inside, outermost first, with the repetition each was on */
  type Path[ID] = List[(ID, Int)]

  /** How many places are kept for each issue */
  val placeLimit: Int = 5

  /** How many different issues are kept. An issue can hold a number that's different on each pass. */
  val issueLimit: Int = 20

  /** Something that went wrong with a pass, told apart as its message would be */
  enum Issue {
    case AlreadyMet(conditions: List[StopCondition])
    case NoProgress
    /** @param reps how many repetitions the pass played */
    case TooSlow(estimatedReps: Long, reps: Int)
    case ReachedCap(cap: Int)
    /** The conditions that a repetition went past, when it was asked to stop before it did */
    case WentPast(conditions: List[StopCondition])
  }

  /** Where an issue happened
    *
    * @param pass the index of the pass
    * @param rep the step's own repetition, if it happened on one
    */
  final case class Place[ID](pass: Int, path: Path[ID], rep: Option[Int])

  /** @param first the first few places it happened, in order
    * @param count how many places it happened */
  final case class Places[ID](first: Vector[Place[ID]], count: Int) {
    def add(place: Place[ID]): Places[ID] =
      Places(if (first.size < placeLimit) first :+ place else first, count + 1)
  }

  def empty[ID]: LoopTally[ID] =
    LoopTally(
      count = 0, fewest = 0, most = 0, latestReps = 0, alwaysMet = true, first = Vector.empty, issues = Vector.empty, hasMoreIssues = false
    )

  private def isMet(outcome: LoopRun.Outcome): Boolean =
    outcome match {
      case LoopRun.Outcome.AlreadyMet(_) | LoopRun.Outcome.Met(_) => true
      case _ => false
    }

  /** What went wrong with a pass, each with the step's own repetition that it happened on, if it
    * happened on one */
  def issuesOf(run: LoopRun): List[(Issue, Option[Int])] = {
    val ending = run.outcome match {
      case LoopRun.Outcome.AlreadyMet(conditions) => Some(Issue.AlreadyMet(conditions))
      case LoopRun.Outcome.NoProgress => Some(Issue.NoProgress)
      case LoopRun.Outcome.TooSlow(estimate) => Some(Issue.TooSlow(estimate, run.reps))
      case LoopRun.Outcome.ReachedCap(cap) => Some(Issue.ReachedCap(cap))
      case LoopRun.Outcome.Met(_) | LoopRun.Outcome.StoppedBefore(_) | LoopRun.Outcome.ReachedMax(_) => None
    }
    ending.map((_, None)).toList ++ run.passedOn.map(passed => (Issue.WentPast(passed.conditions), Some(passed.rep)))
  }
}

/** What's kept of the passes of a step that repeats until a condition is met, as the plan is played.
  * Its size doesn't grow with how many there are, as a step can be passed millions of times.
  *
  * @param latestReps how many repetitions the latest pass played
  * @param alwaysMet whether the condition was met by the end of every pass so far
  * @param first the first few passes, and where each was played
  * @param issues each different thing that went wrong, in the order they first did
  * @param hasMoreIssues whether there were others, which aren't kept
  */
final case class LoopTally[ID](
  count: Int,
  fewest: Int,
  most: Int,
  latestReps: Int,
  alwaysMet: Boolean,
  first: Vector[(LoopRun, LoopTally.Path[ID])],
  issues: Vector[(LoopTally.Issue, LoopTally.Places[ID])],
  hasMoreIssues: Boolean
) {
  import LoopTally.{Place, Places, issueLimit}

  def add(run: LoopRun, path: LoopTally.Path[ID]): LoopTally[ID] = {
    val (updatedIssues, more) =
      LoopTally.issuesOf(run).foldLeft((issues, hasMoreIssues)) { case ((issues, more), (issue, rep)) =>
        val place = Place(count, path, rep)
        issues.indexWhere(_._1 == issue) match {
          case -1 if issues.size < issueLimit => (issues :+ (issue, Places(Vector(place), count = 1)), more)
          case -1 => (issues, true)
          case index => (issues.updated(index, (issue, issues(index)._2.add(place))), more)
        }
      }

    LoopTally(
      count = count + 1,
      fewest = if (count == 0) run.reps else math.min(fewest, run.reps),
      most = math.max(most, run.reps),
      latestReps = run.reps,
      alwaysMet = alwaysMet && LoopTally.isMet(run.outcome),
      first = if (first.size < LoopPasses.firstLimit) first :+ (run, path) else first,
      issues = updatedIssues,
      hasMoreIssues = more
    )
  }
}
