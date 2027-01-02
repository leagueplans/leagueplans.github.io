package com.leagueplans.ui.dom.planning.player.stats

import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class SkillSummaryTest extends AnyFreeSpec with Matchers {
  "SkillSummary" - {
    "the total exp in place of a level" - {
      def test(exp: Long, text: String) =
        withClue(exp)(SkillSummary.compact(exp * 10) shouldBe text)

      "is shortened from a thousand, and again from a million" in {
        test(0, "0")
        test(999, "999")
        test(1000, "1.0K")
        test(15000, "15.0K")
        test(1000000, "1.00M")
        test(13934431, "13.93M")
      }

      "rounds down, so that it's never more than there is" in {
        test(1999, "1.9K")
        test(999999, "999.9K")
        test(1999999, "1.99M")
      }

      "can be every skill's 200 million" in {
        test(24 * 200000000L, "4800.00M")
      }
    }

    "the total exp gained reads as a skill's does, however large" in {
      SkillSummary.shorten(450) shouldBe "45"
      SkillSummary.shorten(2450000) shouldBe "245K"
      SkillSummary.shorten(Int.MaxValue) shouldBe "214.74M"
      SkillSummary.shorten(3000000000L) shouldBe "300.00M"
    }
  }
}
