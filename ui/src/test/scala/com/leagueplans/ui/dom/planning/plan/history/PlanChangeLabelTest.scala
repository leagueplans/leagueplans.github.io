package com.leagueplans.ui.dom.planning.plan.history

import com.leagueplans.ui.dom.planning.plan.history.PlanHistory.Change
import com.leagueplans.ui.model.plan.Plan
import com.leagueplans.ui.model.player.mode.{GridMaster, MainGame}
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class PlanChangeLabelTest extends AnyFreeSpec with Matchers {
  "PlanChangeLabel" - {
    "names the new game mode" in {
      PlanChangeLabel.describe(Change.Settings(Plan.Settings.Deferred(MainGame), Plan.Settings.Deferred(GridMaster))) shouldEqual
        s"Change game mode to ${GridMaster.name}"
    }

    "gives the new name" in {
      PlanChangeLabel.describe(Change.Name("Old", "New")) shouldEqual "Rename plan to “New”"
    }

    "cuts a long name short" in {
      PlanChangeLabel.describe(Change.Name("Old", "a" * 100)) shouldEqual s"Rename plan to “${"a" * 60}…”"
    }
  }
}
