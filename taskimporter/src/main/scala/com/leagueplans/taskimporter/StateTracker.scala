package com.leagueplans.taskimporter

import com.leagueplans.common.model.LeagueTask
import com.leagueplans.taskimporter.DecisionMaker.Decision
import com.raquo.airstream.core.{EventStream, Signal}
import com.raquo.airstream.state.Var
import com.raquo.laminar.api.enrichSource
import com.raquo.laminar.modifiers.Binder

import scala.collection.immutable.SortedMap

object StateTracker {
  object State {
    def initial(existingTasks: List[LeagueTask], newTasks: List[LeagueTask]): State =
      State(
        processedTasks = List.empty,
        existingTasks.map(task => task.id -> task).to(SortedMap),
        newTasks.map(task => task.id -> task).to(SortedMap),
        nextNewTaskID = existingTasks.map(_.id).maxOption.getOrElse(0) + 1
      )
  }

  final case class State(
    processedTasks: List[LeagueTask],
    remainingExistingTasks: SortedMap[Int, LeagueTask],
    remainingNewTasks: SortedMap[Int, LeagueTask],
    nextNewTaskID: Int
  ) {
    /** Ignores a decision about a task that's already been dealt with. The page takes a moment
      * to move on to the next task, so clicking a button twice quickly gives the same decision
      * twice. Following both would write the task twice.
      */
    def handle(decision: Decision): State =
      decision match {
        case Decision.New(task) if remainingNewTasks.contains(task.id) =>
          copy(
            processedTasks = processedTasks :+ task.copy(id = nextNewTaskID),
            remainingNewTasks = remainingNewTasks - task.id,
            nextNewTaskID = nextNewTaskID + 1
          )

        case Decision.Merge(existingTask, newTask, mergedTask)
          if remainingExistingTasks.contains(existingTask.id) && remainingNewTasks.contains(newTask.id) =>
          copy(
            processedTasks = processedTasks :+ mergedTask,
            remainingExistingTasks = remainingExistingTasks - existingTask.id,
            remainingNewTasks = remainingNewTasks - newTask.id
          )

        case _ =>
          this
      }
  }

  def apply(
    initialExistingTasks: List[LeagueTask],
    initialNewTasks: List[LeagueTask],
    decisionStream: EventStream[Decision]
  ): (Binder.Base, Signal[State]) = {
    val initialState = State.initial(initialExistingTasks, initialNewTasks)
    val stateVar = Var(initialState)
    // Debouncing here avoids repainting on changes to the state when processing the
    // initial exact task merges
    val signal = stateVar.signal.changes.debounce(ms = 10).toSignal(initialState)

    (decisionStream --> stateVar.updater[Decision](_.handle(_)), signal)
  }
}
