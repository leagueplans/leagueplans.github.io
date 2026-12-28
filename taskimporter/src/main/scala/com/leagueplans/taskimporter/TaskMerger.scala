package com.leagueplans.taskimporter

import com.leagueplans.common.model.LeagueTask

import scala.collection.mutable

object TaskMerger {
  /** Pairs up the tasks with the same name and description.
    *
    * A league can have several tasks that share both, such as one in each of two areas. Those that
    * already have the same details for the league are paired first, and the rest in the order they're
    * listed. That way, importing a league again gives each of them the ID it had before.
    *
    * A task is never paired with one that has different details for the same league. It could be a
    * correction, or another of the league's tasks, so it's left for a person to decide.
    */
  def mergeExact(
    existingTasks: List[LeagueTask],
    newTasks: List[LeagueTask]
  ): List[DecisionMaker.Decision.Merge] = {
    val (unchanged, others) = pairUp(existingTasks, newTasks)((existingTask, newTask) =>
      mergePrioExisting(existingTask, newTask) == existingTask
    )
    val (added, _) = pairUp(
      existingTasks.filterNot(unchanged.contains),
      others
    )((existingTask, newTask) => !isDifferentInALeague(existingTask, newTask))

    val pairs = unchanged ++ added
    existingTasks.flatMap(existingTask =>
      pairs.get(existingTask).map(newTask =>
        DecisionMaker.Decision.Merge(existingTask, newTask, mergePrioExisting(existingTask, newTask))
      )
    )
  }

  /** Gives each existing task the first new one with its name and description that fits, if there is one
    *
    * @return the pairs, and the new tasks that aren't in one
    */
  private def pairUp(existingTasks: List[LeagueTask], newTasks: List[LeagueTask])(
    fits: (LeagueTask, LeagueTask) => Boolean
  ): (Map[LeagueTask, LeagueTask], List[LeagueTask]) = {
    val remaining = newTasks.groupBy(nameAndDescription).to(mutable.Map)
    val pairs = existingTasks.flatMap { existingTask =>
      val key = nameAndDescription(existingTask)
      val candidates = remaining.getOrElse(key, List.empty)
      candidates.find(fits(existingTask, _)).map { newTask =>
        remaining.update(key, candidates.diff(List(newTask)))
        existingTask -> newTask
      }
    }.toMap
    val paired = pairs.values.toSet
    (pairs, newTasks.filterNot(paired.contains))
  }

  private def isDifferentInALeague(existingTask: LeagueTask, newTask: LeagueTask): Boolean = {
    def differs[T](properties: LeagueTask => Option[T]): Boolean =
      properties(existingTask).zip(properties(newTask)).exists(_ != _)

    differs(_.leagues1Props) || differs(_.leagues2Props) || differs(_.leagues3Props) ||
      differs(_.leagues4Props) || differs(_.leagues5Props) || differs(_.leagues6Props)
  }

  private def nameAndDescription(task: LeagueTask): (String, String) =
    (task.name, task.description)

  /** Keeps the existing task's name and description. The new task's details for its own league
    * replace any the existing task has, as they do when a league's list is imported again to
    * correct it.
    */
  def mergePrioExisting(existingTask: LeagueTask, newTask: LeagueTask): LeagueTask =
    existingTask.copy(
      leagues1Props = newTask.leagues1Props.orElse(existingTask.leagues1Props),
      leagues2Props = newTask.leagues2Props.orElse(existingTask.leagues2Props),
      leagues3Props = newTask.leagues3Props.orElse(existingTask.leagues3Props),
      leagues4Props = newTask.leagues4Props.orElse(existingTask.leagues4Props),
      leagues5Props = newTask.leagues5Props.orElse(existingTask.leagues5Props),
      leagues6Props = newTask.leagues6Props.orElse(existingTask.leagues6Props)
    )

  /** As [[mergePrioExisting]], but takes the new task's name and description */
  def mergePrioNew(existingTask: LeagueTask, newTask: LeagueTask): LeagueTask =
    mergePrioExisting(existingTask, newTask).copy(
      name = newTask.name,
      description = newTask.description
    )
}
