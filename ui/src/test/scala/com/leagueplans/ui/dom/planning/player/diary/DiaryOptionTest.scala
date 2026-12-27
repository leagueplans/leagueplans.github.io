package com.leagueplans.ui.dom.planning.player.diary

import com.leagueplans.ui.model.player.diary.{DiaryRegion, DiaryTier}
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class DiaryOptionTest extends AnyFreeSpec with Matchers {
  "DiaryOption" - {
    "names a tier's button by its region, and says when the tier is complete" in {
      DiaryOption.tierName(DiaryRegion.Ardougne, DiaryTier.Easy, complete = false) shouldBe "Ardougne easy tier"
      DiaryOption.tierName(DiaryRegion.Kourend, DiaryTier.Elite, complete = true) shouldBe "Kourend & Kebos elite tier, complete"
    }
  }
}
