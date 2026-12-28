package com.leagueplans.ui.dom.planning.plan.history

import com.leagueplans.ui.dom.planning.forest.Forester
import com.leagueplans.ui.model.common.History
import com.leagueplans.ui.model.common.forest.{Forest, ForestChange}
import com.leagueplans.ui.model.plan.Step
import com.raquo.airstream.core.{EventStream, Observer, Transaction}
import com.raquo.airstream.eventbus.EventBus
import com.raquo.airstream.state.{StrictSignal, Var}

object PlanHistory {
  type Change = ForestChange[Step.ID, Step]

  enum Outcome {
    case Undone(change: Change)
    case Redone(change: Change)
    /** The change was discarded, because part of what it touched has changed since */
    case UndoConflict(change: Change)
    /** The change was discarded, because part of what it touched has changed since */
    case RedoConflict(change: Change)
  }

  final case class Status(nextUndo: Option[Change], nextRedo: Option[Change])
}

/** Makes changes to the open plan, and undoes and redoes them in the order they were made.
  *
  * @param saveSteps told of every update to the steps that's made here, undoing and redoing included
  */
final class PlanHistory(initialSteps: Forest[Step.ID, Step], saveSteps: Observer[List[Forest.Update[Step.ID, Step]]]) {
  import PlanHistory.{Change, Outcome, Status}

  // Measured in Node on a 1,455-step plan. 200 everyday changes held a few MB, or about
  // 13 MB for edits to the roots of a flat plan, since each change copies the list of roots.
  // The weight budget, roughly 20-26 MB, keeps all of those, but also bounds extremes, such
  // as 200 deletions of the whole plan, which held 270 MB.
  private var history = History.empty[Change](maxChanges = 200, maxWeight = 1_000_000)
  private val statusState = Var(Status(None, None))
  val status: StrictSignal[Status] = statusState.signal

  private val outcomeBus = EventBus[Outcome]()
  /** Emitted after the plan has been updated */
  val outcomes: EventStream[Outcome] = outcomeBus.events

  /** The plan's steps. All local edits to them must go through this, or they can't be undone. */
  val forester: Forester[Step.ID, Step] =
    Forester(initialSteps, saveSteps, onChange = change => setHistory(history.record(change)))

  /** Makes an edit to the plan, then passes on the change that it recorded, or `None` if it made no
    * difference. An edit that makes several changes gives the last one.
    *
    * An edit only counts if it's made by the time any transactions that it starts have ended. Like
    * [[Forester.batch]], this is deferred when called from within an Airstream transaction. */
  def track(edit: => Unit)(onComplete: Option[Change] => Unit): Unit =
    // Transactions started inside another run in order, each with those that it starts in turn. So
    // changes made before this are already in the history, and ones made after it aren't yet.
    Transaction { _ =>
      val previous = history.undoStack.headOption
      edit
      Transaction(_ => onComplete(history.undoStack.headOption.filterNot(change => previous.exists(_ eq change))))
    }

  /** Undoes the most recent change. Like [[Forester.batch]], this is deferred when called from within
    * an Airstream transaction. */
  def undo(): Unit =
    // Read once the changes made before this are in the history, as for tracking one
    Transaction(_ =>
      history.undoStack.headOption.foreach(change =>
        forester.undo(change) { applied =>
          setHistory(if (applied) history.undone else history.withoutNextUndo)
          outcomeBus.emit(if (applied) Outcome.Undone(change) else Outcome.UndoConflict(change))
        }
      )
    )

  /** Redoes the most recently undone change. Like [[Forester.batch]], this is deferred when called
    * from within an Airstream transaction. */
  def redo(): Unit =
    Transaction(_ =>
      history.redoStack.headOption.foreach(change =>
        forester.redo(change) { applied =>
          setHistory(if (applied) history.redone else history.withoutNextRedo)
          outcomeBus.emit(if (applied) Outcome.Redone(change) else Outcome.RedoConflict(change))
        }
      )
    )

  private def setHistory(updated: History[Change]): Unit = {
    history = updated
    statusState.set(Status(updated.undoStack.headOption, updated.redoStack.headOption))
  }
}
