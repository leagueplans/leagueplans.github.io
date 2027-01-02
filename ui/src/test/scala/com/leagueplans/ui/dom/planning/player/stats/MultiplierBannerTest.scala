package com.leagueplans.ui.dom.planning.player.stats

import com.leagueplans.common.model.Skill
import com.leagueplans.ui.model.plan.ExpMultiplier.Kind
import com.leagueplans.ui.model.plan.MultiplierGroups.{Bonus, Group}
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class MultiplierBannerTest extends AnyFreeSpec with Matchers {
  private def group(multiplier: Double): Group =
    Group("All skills", Skill.ordered, multiplier, next = None, bonuses = List.empty, multiplier, multiplier)

  "MultiplierBanner" - {
    "a multiplier's description" - {
      "says what it was before the focused step, if that changed it" in {
        MultiplierBanner.describe(group(8), before = Some(group(5))) shouldBe "All skills: 8× xp (was 5× before this step)"
      }

      "says nothing of the focused step otherwise" in {
        MultiplierBanner.describe(group(8), before = Some(group(8))) shouldBe "All skills: 8× xp"
        MultiplierBanner.describe(group(8), before = None) shouldBe "All skills: 8× xp"
      }
    }

    "a bonus shows whether it adds to the multiplier or multiplies it" in {
      MultiplierBanner.adds(Bonus("Row", earned = true, 2, Kind.Additive)) shouldBe "+2×"
      MultiplierBanner.adds(Bonus("Row", earned = true, 1.5, Kind.Multiplicative)) shouldBe "×1.5"
    }
  }
}
