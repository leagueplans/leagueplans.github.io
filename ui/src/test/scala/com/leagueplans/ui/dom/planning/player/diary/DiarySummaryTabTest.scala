package com.leagueplans.ui.dom.planning.player.diary

import com.leagueplans.ui.model.player.diary.{DiaryRegion, DiaryTask, DiaryTier}
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class DiarySummaryTabTest extends AnyFreeSpec with Matchers {
  "DiarySummaryTab" - {
    "a tier is complete once all of its tasks are" in {
      val tier = List(1, 2).map(DiaryTask(_, DiaryRegion.Varrock, DiaryTier.Easy, ""))
      DiarySummaryTab.isTierComplete(tier, Set(1, 3)) shouldBe false
      DiarySummaryTab.isTierComplete(tier, Set(1, 2, 3)) shouldBe true
    }
  }
}
