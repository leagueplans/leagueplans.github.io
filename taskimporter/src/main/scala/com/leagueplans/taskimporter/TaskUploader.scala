package com.leagueplans.taskimporter

import com.leagueplans.common.model.LeagueTask
import com.leagueplans.uicommon.dom.form.JsonFileInput
import com.raquo.airstream.core.Signal
import com.raquo.airstream.state.Var
import com.raquo.laminar.api.{L, enrichSource, seqToModifier, textToTextNode}

object TaskUploader {
  /** @return the existing tasks and the new ones, once both have been loaded */
  def apply(): (L.Div, Signal[Option[(List[LeagueTask], List[LeagueTask])]]) = {
    val (existingTasksNode, existingTasks) = input("existing-tasks-input", "Existing tasks:")
    val (newTasksNode, newTasks) = input("new-tasks-input", "Tasks to merge in:")

    val tasks = existingTasks.combineWith(newTasks).map((existing, toMerge) => existing.zip(toMerge))
    (L.div(existingTasksNode, newTasksNode), tasks)
  }

  private def input(id: String, description: String): (List[L.Modifier[L.Div]], Signal[Option[List[LeagueTask]]]) = {
    val file = Var(TaskFile.none)
    val (input, label, tasks) =
      JsonFileInput[List[LeagueTask]](id, onError = error => file.update(_.failed(error)))

    val nodes = List[L.Modifier[L.Div]](
      label.amend(description),
      input.amend(tasks.changes.collectSome --> file.updater[List[LeagueTask]](_.read(_))),
      L.child.maybe <-- file.signal.map(_.problem.map(L.p(L.role("alert"), _)))
    )
    (nodes, file.signal.map(_.tasks).distinct)
  }
}
