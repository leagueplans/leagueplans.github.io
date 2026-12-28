package com.leagueplans.ui.dom.planning.plan.history

import com.leagueplans.ui.dom.planning.forest.Forester
import com.leagueplans.ui.model.common.History
import com.leagueplans.ui.model.common.forest.ForestChange
import com.leagueplans.ui.model.plan.{Plan, Step}
import com.leagueplans.ui.storage.model.{Rename, StepUpdates}
import com.raquo.airstream.core.{EventStream, Observer, Transaction}
import com.raquo.airstream.eventbus.EventBus
import com.raquo.airstream.state.{StrictSignal, Var}

object PlanHistory {
  enum Change extends History.Change {
    case Steps(change: ForestChange[Step.ID, Step])
    case Settings(before: Plan.Settings, after: Plan.Settings)
    case Name(before: String, after: String)

    def weight: Int =
      this match {
        case Steps(change) => change.weight
        // Like a step's data, what's in the settings isn't counted
        case _: (Settings | Name) => 20
      }
  }

  enum Outcome {
    case Undone(change: Change)
    case Redone(change: Change)
    /** The change was discarded, because part of what it touched has changed since */
    case UndoConflict(change: Change)
    /** The change was discarded, because part of what it touched has changed since */
    case RedoConflict(change: Change)
  }

  final case class Status(nextUndo: Option[Change], nextRedo: Option[Change])

  /** A part of the plan that's only ever replaced as a whole
    *
    * @param save told of every value that's set here, undoing and redoing included
    * @param onChange told of the values before and after each change that can be undone
    */
  private final class Field[T](initial: T, save: T => Unit, onChange: (T, T) => Unit) {
    private val state = Var(initial)
    val signal: StrictSignal[T] = state.signal

    def set(value: T): Unit =
      state.update { current =>
        if (value != current) {
          save(value)
          onChange(current, value)
        }
        value
      }

    /** Goes from one side of a change to the other, unless the value has changed since */
    def travel(from: T, to: T)(onComplete: Boolean => Unit): Unit =
      state.update { current =>
        val applies = current == from
        if (applies) save(to)
        onComplete(applies)
        if (applies) to else current
      }

    /** For a value that's already been saved. It can't be undone. */
    def inject(value: T): Unit =
      state.set(value)
  }
}

/** Makes changes to the open plan, and undoes and redoes them in the order they were made.
  *
  * @param save told of every update that's made here, undoing and redoing included
  */
final class PlanHistory(initialPlan: Plan, save: Observer[StepUpdates | Plan.Settings | Rename]) {
  import PlanHistory.{Change, Field, Outcome, Status}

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
    Forester(
      initialPlan.steps,
      Observer(updates => save.onNext(StepUpdates(updates))),
      onChange = change => record(Change.Steps(change))
    )

  private val settingsField =
    Field(initialPlan.settings, save.onNext, (before, after) => record(Change.Settings(before, after)))
  val settings: StrictSignal[Plan.Settings] = settingsField.signal

  private val nameField =
    Field(initialPlan.name, name => save.onNext(Rename(name)), (before, after) => record(Change.Name(before, after)))
  val name: StrictSignal[String] = nameField.signal

  def changeSettings(settings: Plan.Settings): Unit =
    settingsField.set(settings)

  def rename(name: String): Unit =
    nameField.set(name)

  /** Applies an update that's already been saved, such as one from another tab. It can't be undone. */
  def inject(update: Plan.Settings | Rename): Unit =
    update match {
      case settings: Plan.Settings => settingsField.inject(settings)
      case Rename(name) => nameField.inject(name)
    }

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
        travelBack(change) { applied =>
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
        travelForwards(change) { applied =>
          setHistory(if (applied) history.redone else history.withoutNextRedo)
          outcomeBus.emit(if (applied) Outcome.Redone(change) else Outcome.RedoConflict(change))
        }
      )
    )

  private def travelBack(change: Change)(onComplete: Boolean => Unit): Unit =
    change match {
      case Change.Steps(change) => forester.undo(change)(onComplete)
      case Change.Settings(before, after) => settingsField.travel(from = after, to = before)(onComplete)
      case Change.Name(before, after) => nameField.travel(from = after, to = before)(onComplete)
    }

  private def travelForwards(change: Change)(onComplete: Boolean => Unit): Unit =
    change match {
      case Change.Steps(change) => forester.redo(change)(onComplete)
      case Change.Settings(before, after) => settingsField.travel(from = before, to = after)(onComplete)
      case Change.Name(before, after) => nameField.travel(from = before, to = after)(onComplete)
    }

  private def record(change: Change): Unit =
    setHistory(history.record(change))

  private def setHistory(updated: History[Change]): Unit = {
    history = updated
    statusState.set(Status(updated.undoStack.headOption, updated.redoStack.headOption))
  }
}
