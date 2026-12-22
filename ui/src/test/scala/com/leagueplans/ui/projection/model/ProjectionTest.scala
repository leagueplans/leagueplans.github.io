package com.leagueplans.ui.projection.model

import com.leagueplans.common.model.Skill
import com.leagueplans.ui.model.player.ViewerAccount
import com.leagueplans.ui.model.player.mode.MainGame
import com.leagueplans.ui.model.player.skill.{Exp, Stats}
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class ProjectionTest extends AnyFreeSpec with Matchers {
  "Projection" - {
    "applies the viewer's account to every player it holds" in {
      def player(xp: Int) = MainGame.settings.initialPlayer.copy(stats = Stats(Skill.Fishing -> Exp(xp)))
      val account = ViewerAccount(jagexAccount = true, authenticator = false)
      Projection(player(1), player(2), player(3), focusID = None).withAccount(account) shouldBe
        Projection(account.applyTo(player(1)), account.applyTo(player(2)), account.applyTo(player(3)), focusID = None)
    }
  }
}
