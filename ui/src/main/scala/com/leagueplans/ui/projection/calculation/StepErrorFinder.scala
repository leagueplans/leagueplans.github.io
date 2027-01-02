package com.leagueplans.ui.projection.calculation

import com.leagueplans.common.model.Item
import com.leagueplans.ui.model.common.forest.Forest
import com.leagueplans.ui.model.plan.Effect
import com.leagueplans.ui.model.plan.Effect.{CompleteDiaryTask, CompleteGridTile, CompleteLeagueTask, CompleteQuest}
import com.leagueplans.ui.model.plan.{ExpTarget, ItemsUsed, Plan, Repetitions, Step, StopCondition}
import com.leagueplans.ui.model.player.shop.Purchases
import com.leagueplans.ui.model.player.{Cache, Player, UnknownTask}
import com.leagueplans.ui.projection.calculation.StepErrorFinder.Findings
import com.leagueplans.ui.projection.calculation.loops.{LoopMessages, LoopTally, StopConditions}
import com.leagueplans.ui.projection.calculation.validation.{EffectValidator, RequirementValidator}
import com.leagueplans.ui.projection.model.{LoopPasses, StepError, StepTiming}
import com.leagueplans.uicommon.utils.scala.IntOps.ordinal
import org.scalajs.dom
import org.scalajs.macrotaskexecutor.MacrotaskExecutor.Implicits.global

import scala.concurrent.Future
import scala.concurrent.duration.Duration

object StepErrorFinder {
  /** @param loops how the passes of each step that repeats until a condition is met played out
    * @param timings when each step happens and how long it takes
    * @param endTime how long the whole plan takes
    */
  final case class Findings(
    errors: Map[Step.ID, List[StepError]],
    loops: Map[Step.ID, LoopPasses],
    timings: Map[Step.ID, StepTiming],
    endTime: Duration
  )

  /** Whether a step that the step is part of plays more than one repetition at a time */
  def insideLoop(forest: Forest[Step.ID, Step], loops: Map[Step.ID, LoopTally[Step.ID]], id: Step.ID): Boolean =
    forest.ancestors(id).exists(repeats(forest, loops, _))

  /** Whether the step plays more than one repetition at a time */
  private def repeats(forest: Forest[Step.ID, Step], loops: Map[Step.ID, LoopTally[Step.ID]], id: Step.ID): Boolean =
    forest.get(id).exists(_.repetitions match {
      case Repetitions.Fixed(n) => n > 1
      case Repetitions.Until(_, _) => loops.get(id).exists(_.most > 1)
    })
}

/** @param initialPlayer the player before the plan's first step */
final class StepErrorFinder(settings: Plan.Settings, initialPlayer: Player, resolver: EffectResolver, cache: Cache) {
  private val maybeLeague = settings.maybeLeaguePointScoring.map(_.league)
  private val purchases = Purchases(settings, cache)
  /** The step that first completed something, and the position there of the effect that did. A step
    * that repeats completes it again without a problem, but another effect doesn't. */
  private type CompletedBy = (Step.ID, Int)
  /** A step's problems, and which of its repetitions they're from */
  private type Problems = (repetition: Int, errors: List[StepError])
  private type Acc = (Map[Step.ID, Problems], Map[Effect, CompletedBy], Map[Step.ID, Int], Player)
  private val looping = StepLooping[Acc](resolver, cache, _._4)
  // Most edits are to a step some way into the plan, and everything before it stays as it was
  private val checkpoints = ForestFolder.Checkpoints[Step, Step.ID, Acc](playsTheSame)

  /** Whether two versions of a step differ only in what doesn't affect how the plan plays out */
  private def playsTheSame(a: Step, b: Step): Boolean =
    a == b || a.deepCopy(description = b.description, location = b.location) == b

  /** Keeps its progress, so that finding a plan's errors again after a change is quicker the later
    * in the plan the change is. Abort the last search before starting another. */
  def findAsync(
    forest: Forest[Step.ID, Step],
    signal: dom.AbortSignal
  ): Future[Option[Findings]] =
    ForestFolder.foldLeftAsync(
      forest,
      (Map.empty[Step.ID, Problems], Map.empty[Effect, CompletedBy], Map.empty[Step.ID, Int], initialPlayer),
      signal,
      looping,
      checkpoints = Some(checkpoints)
    ) { case ((errors, completionOwners, processedReps, player), step, reps) =>
      val priorReps = processedReps.getOrElse(step.id, 0)
      val newProcessedReps = processedReps + (step.id -> (priorReps + reps))
      val (finalErrors, finalOwners, finalPlayer) =
        (0 until reps).foldLeft((errors, completionOwners, player)) { case ((errors, owners, repPlayer), repIndex) =>
          val overallReps = priorReps + repIndex + 1
          if (errors.contains(step.id))
            (errors, owners, resolver.resolveStep(repPlayer, step, reps = 1))
          else {
            val (stepErrors, updatedPlayer, updatedOwners) = validateStep(step.id, repPlayer, step, owners)
            val newErrors = if (stepErrors.isEmpty) errors else errors + (step.id -> (overallReps, stepErrors))
            (newErrors, updatedOwners, updatedPlayer)
          }
        }
      (finalErrors, finalOwners, newProcessedReps, finalPlayer)
    }
    .map(_.map { case ForestFolder.Result((errors, _, _, _), tallies, timings, elapsed) =>
      val loops = tallies.flatMap((id, tally) => forest.get(id).flatMap(summarise(_, tally, forest, tallies)).map(id -> _))
      val loopErrors = loops.flatMap((id, passes) => forest.get(id).map(step => id -> loopProblems(step, passes)))
      val conflicts = forest.nodes.map((id, step) => id -> (missingItems(step) ++ unknownTasks(step) ++ targetConflicts(step))).filter(_._2.nonEmpty)
      Findings(
        errors = (errors.keySet ++ loopErrors.keySet ++ conflicts.keySet).iterator.flatMap(id =>
          Option(loopErrors.getOrElse(id, List.empty) ++ conflicts.getOrElse(id, List.empty) ++ errors.get(id).fold(List.empty)(describe(_, timings.get(id))))
            .filter(_.nonEmpty)
            .map(id -> _)
        ).toMap,
        loops = loops,
        timings = timings.map((id, timing) => id -> timing.copy(insideLoop = StepErrorFinder.insideLoop(forest, tallies, id))),
        endTime = elapsed.getOrElse(Duration.Zero)
      )
    })

  /** Says which repetition the problems are from, for a step that runs more than once */
  private def describe(problems: Problems, timing: Option[StepTiming]): List[StepError] =
    if (timing.exists(_.totalReps > 1))
      problems.errors.map(e => e.copy(message = s"${problems.repetition.ordinal} time: ${e.message}"))
    else
      problems.errors

  private def summarise(
    step: Step,
    tally: LoopTally[Step.ID],
    forest: Forest[Step.ID, Step],
    loops: Map[Step.ID, LoopTally[Step.ID]]
  ): Option[LoopPasses] =
    step.repetitions match {
      case Repetitions.Fixed(_) =>
        None
      case Repetitions.Until(condition, _) =>
        def repeating(id: Step.ID): Option[String] =
          Option.when(StepErrorFinder.repeats(forest, loops, id))(forest.get(id).fold("")(_.description))
        Some(LoopMessages.summarise(tally, condition, step.description, repeating, cache))
    }

  private def loopProblems(step: Step, passes: LoopPasses): List[StepError] =
    passes.problems.map(problem => StepError(StepError.Source.Repetitions(step.repetitions), problem.message))

  /** The effects and requirements that use an item that isn't in the game. [[LoopMessages]] covers the
    * conditions that a step repeats until. */
  private def missingItems(step: Step): List[StepError] = {
    def problems(source: StepError.Source, items: Set[Item.ID]): List[StepError] =
      items.toList.flatMap(cache.problemWith).distinct.map(StepError(source, _))

    step.requirements.zipWithIndex.flatMap((requirement, index) =>
      problems(StepError.Source.Requirement(index, requirement), ItemsUsed.by(requirement))
    ) ++
      step.directEffects.underlying.zipWithIndex.flatMap((effect, index) =>
        problems(StepError.Source.Effect(index, effect), ItemsUsed.by(effect))
      )
  }

  /** The effects that complete a quest, task, or grid tile there's no data for */
  private def unknownTasks(step: Step): List[StepError] =
    step.directEffects.underlying.zipWithIndex.flatMap((effect, index) =>
      UnknownTask.problemWith(effect, cache).map(StepError(StepError.Source.Effect(index, effect), _))
    )

  /** Effects that take a skill to a target the step repeats until, or past it, in one repetition,
    * which stops the step after its first. Only targets that stop the step on their own count. */
  private def targetConflicts(step: Step): List[StepError] =
    step.repetitions match {
      case Repetitions.Fixed(_) =>
        List.empty
      case Repetitions.Until(condition, _) =>
        val targets = StopConditions.sufficientLeaves(condition).collect {
          case StopCondition.SkillReaches(skill, target, _) => (skill, target)
        }
        step.directEffects.underlying.zipWithIndex.flatMap {
          case (effect @ Effect.GainExpToTarget(skill, reached, _), index) =>
            targets.collectFirst {
              case (`skill`, target) if reached.goal.raw >= target.goal.raw =>
                StepError(
                  StepError.Source.Effect(index, effect),
                  s"This reaches ${describe(target)} the first time the step runs, so the step won't repeat"
                )
            }
          case _ =>
            None
        }
    }

  private def describe(target: ExpTarget): String =
    target match {
      case ExpTarget.AtLevel(level) => s"level $level"
      case ExpTarget.AtExp(exp) => s"$exp xp"
    }

  private def validateStep(
    stepId: Step.ID,
    player: Player,
    step: Step,
    completionOwners: Map[Effect, CompletedBy]
  ): (List[StepError], Player, Map[Effect, CompletedBy]) = {
    val requirementErrors =
      step.requirements.zipWithIndex.flatMap((requirement, index) =>
        RequirementValidator.validate(requirement)(player, maybeLeague, cache).map(
          StepError(StepError.Source.Requirement(index, requirement), _)
        )
      )
    val (effectErrors, postEffectsPlayer, updatedOwners) =
      step.directEffects.underlying.zipWithIndex.foldLeft((List.empty[StepError], player, completionOwners)) {
        case ((errorAcc, preEffectPlayer, owners), (effect, index)) =>
          val postEffectPlayer = resolver.resolve(preEffectPlayer, effect)
          val errors =
            if (owners.get(effect).contains((stepId, index))) List.empty
            else EffectValidator.validate(effect)(preEffectPlayer, postEffectPlayer, maybeLeague, cache, purchases)
          val newOwners = recordOwnership(effect, (stepId, index), owners)
          (errorAcc ++ errors.map(StepError(StepError.Source.Effect(index, effect), _)), postEffectPlayer, newOwners)
      }
    (requirementErrors ++ effectErrors, postEffectsPlayer, updatedOwners)
  }

  private def recordOwnership(
    effect: Effect,
    completedBy: CompletedBy,
    owners: Map[Effect, CompletedBy]
  ): Map[Effect, CompletedBy] =
    effect match {
      case _: CompleteQuest | _: CompleteLeagueTask | _: CompleteDiaryTask | _: CompleteGridTile if !owners.contains(effect) =>
        owners + (effect -> completedBy)
      case _ => owners
    }
}
