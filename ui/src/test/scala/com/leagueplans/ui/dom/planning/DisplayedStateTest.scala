package com.leagueplans.ui.dom.planning

import com.leagueplans.ui.model.common.forest.Forest
import com.leagueplans.ui.model.plan.Step
import com.leagueplans.ui.model.player.league.LeagueStatus
import com.leagueplans.ui.model.player.skill.Stats
import com.leagueplans.ui.model.player.{FocusContext, GridStatus, Player}
import com.leagueplans.ui.projection.model.Projection
import com.raquo.airstream.ownership.ManualOwner
import com.raquo.airstream.state.Var
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

import scala.util.Using

final class DisplayedStateTest extends AnyFreeSpec with Matchers {
  private def playerWith(quest: Int): Player =
    Player(Stats(), Map.empty, Set(quest), Set.empty, LeagueStatus(0, Set.empty, Set.empty), GridStatus(Set.empty))

  private val (before, afterEffects, afterAllReps) = (playerWith(1), playerWith(2), playerWith(3))
  private val step = Step("Step")

  "DisplayedState" - {
    "shows the player at the point chosen, but adds effects after the step's own whichever that is" in {
      val focus = Var(Option(step.id))
      val state = DisplayedState(FocusContext(
        focus.signal,
        Var(Forest.from(Map(step.id -> step), Map(step.id -> List.empty), List(step.id))).signal,
        Var(Projection(before, afterEffects, afterAllReps, focus.now())).signal
      ))

      Using(new ManualOwner) { owner =>
        val displayed = state.displayedPlayer.observe(using owner)
        val atInsertion = state.playerAtInsertion.observe(using owner)
        val baseline = state.baseline.observe(using owner)

        displayed.now() shouldBe afterEffects
        List(RenderMode.Before -> before, RenderMode.AfterEffects -> afterEffects, RenderMode.AfterAllReps -> afterAllReps)
          .foreach { (mode, player) =>
            state.renderMode.set(mode)
            displayed.now() shouldBe player
            atInsertion.now() shouldBe afterEffects
          }

        // What the step changed is measured from before it, so there's nothing to measure without one
        baseline.now() shouldBe Some(before)
        focus.set(None)
        baseline.now() shouldBe None
      }(using _.killSubscriptions()).get
    }
  }
}
