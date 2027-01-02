package com.leagueplans.ui.dom.plans

import com.leagueplans.ui.model.player.mode.*
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class ModeNamesTest extends AnyFreeSpec with Matchers {
  "ModeNames" - {
    "naming a mode" - {
      "drops a league's subtitle" in {
        ModeNames.shortName(LeaguesVI) shouldEqual "Leagues VI"
        ModeNames.shortName(LeaguesIV) shouldEqual "Leagues IV"
      }

      "names a Deadman event by the event" in {
        ModeNames.shortName(Armageddon) shouldEqual "Armageddon"
        ModeNames.shortName(Annihilation) shouldEqual "Annihilation"
      }

      "keeps names without a subtitle" in {
        ModeNames.shortName(MainGame) shouldEqual "Main game"
        ModeNames.shortName(GridMaster) shouldEqual "Grid Master"
        ModeNames.shortName(LeaguesI) shouldEqual "Twisted League"
      }
    }

    "suggesting a plan name" - {
      "uses the mode's short name" in {
        ModeNames.suggestedName(LeaguesVI) shouldEqual "My Leagues VI route"
        ModeNames.suggestedName(Annihilation) shouldEqual "My Annihilation route"
      }
    }
  }
}
