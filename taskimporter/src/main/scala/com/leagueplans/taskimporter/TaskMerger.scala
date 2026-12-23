package com.leagueplans.taskimporter

import com.leagueplans.common.model.LeagueTask

import scala.collection.mutable

object TaskMerger {
  /** Pairs up the tasks with the same name and description.
    *
    * A league can have several tasks that share both, such as one in each of two areas. Those
    * are paired in the order they're listed, so that importing a league again gives each of
    * them the ID it had before.
    */
  def mergeExact(
    existingTasks: List[LeagueTask],
    newTasks: List[LeagueTask]
  ): List[DecisionMaker.Decision.Merge] = {
    val remaining = newTasks.groupBy(nameAndDescription).to(mutable.Map)

    existingTasks.flatMap { existingTask =>
      val key = nameAndDescription(existingTask)
      remaining.getOrElse(key, List.empty) match {
        case newTask :: others =>
          remaining.update(key, others)
          Some(DecisionMaker.Decision.Merge(
            existingTask,
            newTask,
            mergePrioExisting(existingTask, newTask)
          ))
        case Nil =>
          None
      }
    }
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
