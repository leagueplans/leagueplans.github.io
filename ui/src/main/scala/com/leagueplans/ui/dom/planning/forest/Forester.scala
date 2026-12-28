package com.leagueplans.ui.dom.planning.forest

import com.leagueplans.ui.model.common.forest.Forest.Update
import com.leagueplans.ui.model.common.forest.{Forest, ForestChange, ForestInterpreter, ForestResolver, Touched}
import com.leagueplans.uicommon.utils.HasID
import com.raquo.airstream.core.{EventStream, Observer}
import com.raquo.airstream.eventbus.EventBus
import com.raquo.airstream.state.{StrictSignal, Var}

import scala.collection.mutable.ListBuffer

object Forester {
  /** @param onChange told of each change made here, so that it can be undone. It isn't told of
    *                 undoing or redoing one, or of updates that are injected.
    */
  def apply[ID, T](
    forest: Forest[ID, T],
    externalObserver: Observer[List[Forest.Update[ID, T]]],
    onChange: ForestChange[ID, T] => Unit = (_: ForestChange[ID, T]) => ()
  )(using HasID.Aux[T, ID]): Forester[ID, T] =
    new Forester(Var(forest).distinct, externalObserver, onChange)

  /** A group of operations whose updates are emitted together. Each operation applies to the
    * forest as the operations before it left it. */
  final class Batch[ID, T] private[Forester](initial: Forest[ID, T])(using HasID.Aux[T, ID]) {
    private var current = initial
    private val collected = ListBuffer.empty[Update[ID, T]]

    /** The forest, including the effects of the operations so far */
    def forest: Forest[ID, T] =
      current

    def add(data: T): Unit =
      run(_.add(data))

    def add(child: T, parent: ID): Unit =
      run(_.add(child, parent))

    def add(child: T, maybeParent: Option[ID]): Unit =
      run(_.addOption(child, maybeParent))

    def move(child: ID, newParent: ID): Unit =
      run(_.move(child, Some(newParent)))

    def promoteToRoot(child: ID): Unit =
      run(_.move(child, None))

    def remove(id: ID): Unit =
      run(_.remove(id))

    def update(id: ID, f: T => T): Unit =
      run(_.update(id, f))

    def update(data: T): Unit =
      run(_.update(data))

    def reorder(newOrder: List[ID]): Unit =
      run(_.reorder(newOrder))

    private[Forester] def updates: List[Update[ID, T]] =
      collected.toList

    private def run(f: ForestInterpreter[ID, T] => List[Update[ID, T]]): Unit = {
      val updates = f(ForestInterpreter(current))
      current = ForestResolver.resolve(current, updates)
      collected ++= updates
    }
  }
}

/** Optimises updates to the forest, and reports each change so that it can be undone.
  *
  * The updates produced by each operation, or by each [[batch]] of operations, are emitted
  * together, as a single non-empty batch. Each batch is undone as one change, so a
  * gesture that makes several changes should make them in one batch.
  *
  * All local edits to the forest must go through a forester, or they can't be undone. */
final class Forester[ID, T](
  forestState: Var[Forest[ID, T]],
  externalObserver: Observer[List[Forest.Update[ID, T]]],
  onChange: ForestChange[ID, T] => Unit
)(using HasID.Aux[T, ID]) {
  val signal: StrictSignal[Forest[ID, T]] =
    forestState.signal

  private val updateBus = EventBus[List[Update[ID, T]]]()
  /** A stream of _all_ batches handled by this forester, including those that were injected */
  val updates: EventStream[List[Update[ID, T]]] = updateBus.events

  def add(data: T): Unit =
    batch(_.add(data))

  def add(child: T, parent: ID): Unit =
    batch(_.add(child, parent))

  def add(child: T, maybeParent: Option[ID]): Unit =
    batch(_.add(child, maybeParent))

  def move(child: ID, newParent: ID): Unit =
    batch(_.move(child, newParent))

  def promoteToRoot(child: ID): Unit =
    batch(_.promoteToRoot(child))

  def remove(id: ID): Unit =
    batch(_.remove(id))

  def update(id: ID, f: T => T): Unit =
    batch(_.update(id, f))

  def update(data: T): Unit =
    batch(_.update(data))

  def reorder(newOrder: List[ID]): Unit =
    batch(_.reorder(newOrder))

  /** Applies the operations in order, and emits all of their updates as one batch.
    *
    * Everything happens inside the Var's update function. When called from within an Airstream
    * transaction, the function is deferred until the transaction ends, and runs against the
    * result of any earlier batches. Operations that depend on the forest should therefore read
    * it from [[Forester.Batch.forest]], rather than from [[signal]]. */
  def batch(operations: Forester.Batch[ID, T] => Unit): Unit =
    forestState.update { forest =>
      val batch = Forester.Batch(forest)
      operations(batch)
      val updates = batch.updates
      if (updates.nonEmpty) {
        emit(updates)
        ForestChange.between(forest, batch.forest, Touched.from(updates)).foreach(onChange)
      }
      batch.forest
    }

  /** Undoes a change made here, unless what it touched has changed since. Like [[batch]], this is
    * deferred when called from within an Airstream transaction.
    *
    * @param onComplete told whether the change was undone
    */
  def undo(change: ForestChange[ID, T])(onComplete: Boolean => Unit): Unit =
    travel(change.undo, onComplete)

  /** As [[undo]], for making a change again that has been undone */
  def redo(change: ForestChange[ID, T])(onComplete: Boolean => Unit): Unit =
    travel(change.redo, onComplete)

  private def travel(toUpdates: Forest[ID, T] => Option[List[Update[ID, T]]], onComplete: Boolean => Unit): Unit =
    forestState.update { forest =>
      val maybeUpdates = toUpdates(forest)
      // Saved like any other batch, but it isn't a new change
      maybeUpdates.foreach(emit)
      onComplete(maybeUpdates.nonEmpty)
      maybeUpdates.fold(forest)(ForestResolver.resolve(forest, _))
    }

  private def emit(updates: List[Update[ID, T]]): Unit = {
    externalObserver.onNext(updates)
    updateBus.emit(updates)
  }

  /** Intended for batches that should not be propagated to an external observer. They can't
    * be undone either. */
  def inject(updates: List[Update[ID, T]]): Unit =
    forestState.update { forest =>
      val updated = ForestResolver.resolve(forest, updates)
      if (updates.nonEmpty)
        updateBus.emit(updates)
      updated
    }
}
