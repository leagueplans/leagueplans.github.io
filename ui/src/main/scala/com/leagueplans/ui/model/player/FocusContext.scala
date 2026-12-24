package com.leagueplans.ui.model.player

import com.leagueplans.ui.model.common.forest.Forest
import com.leagueplans.ui.model.plan.{Repetitions, Step}
import com.leagueplans.ui.model.plan.Step.ID
import com.leagueplans.ui.model.player.Player
import com.leagueplans.ui.projection.model.Projection
import com.raquo.airstream.core.Signal
import com.raquo.airstream.state.StrictSignal

/** Thin wrapper over worker-computed Projections, with cheap synchronous signals kept local. */
final class FocusContext(
  val focusID: StrictSignal[Option[Step.ID]],
  forest: StrictSignal[Forest[Step.ID, Step]],
  projection: Signal[Projection]
) {
  val focus: Signal[Option[Step]] =
    Signal.combine(focusID, forest).map((maybeID, f) =>
      maybeID.flatMap(f.get)
    ).distinct

  def signalFor(id: Step.ID): Signal[Boolean] =
    focus.map(_.exists(_.id == id)).distinct

  val playerBeforeCurrentFocus: Signal[Player] =
    projection.map(_.playerBeforeStep)

  /** Whether the focused step is played more than once, by repeating or by being part of a step
    * that does */
  private val focusRepeats: Signal[Boolean] =
    Signal.combine(focusID, forest).map((maybeID, forest) =>
      maybeID.exists(id => (id +: forest.ancestors(id)).flatMap(forest.get).exists(_.repetitions != Repetitions.once))
    ).distinct

  /** The player before the focused step, once the worker has worked it out for that step. Edits to
    * the step itself don't change it, so it holds while they're recalculated.
    *
    * There's none if the step is played more than once, as each time could start with a different
    * player. */
  val playerBeforeFocusIfCurrent: Signal[Option[Player]] =
    Signal.combine(focusID, projection, focusRepeats).map((focus, projection, repeats) =>
      Option.when(focus.nonEmpty && projection.focusID == focus && !repeats)(projection.playerBeforeStep)
    )

  val playerAfterEffectsOfCurrentFocus: Signal[Player] =
    projection.map(_.playerAfterEffects)

  val playerAfterAllRepsOfCurrentFocus: Signal[Player] =
    projection.map(_.playerAfterAllReps)

  /** The players before the focused step and after all its repetitions, once the worker has worked
    * them out for that step */
  val playersAroundFocusIfCurrent: Signal[Option[(Player, Player)]] =
    Signal.combine(focusID, projection).map((focus, projection) =>
      Option.when(focus.nonEmpty && projection.focusID == focus)((projection.playerBeforeStep, projection.playerAfterAllReps))
    )
}
