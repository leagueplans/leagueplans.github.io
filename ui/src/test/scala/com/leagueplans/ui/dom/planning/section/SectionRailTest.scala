package com.leagueplans.ui.dom.planning.section

import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class SectionRailTest extends AnyFreeSpec with Matchers {
  private def section(key: SectionKey, group: SectionGroup): SectionDef =
    SectionDef(key, key.toString, group, icon = () => fail("Not needed"), visibleIn = _ => true, render = None)

  "SectionRail" - {
    "puts sections of the same group together, keeping their order" in {
      SectionRail.grouped(List(
        section(SectionKey.Items, SectionGroup.Character),
        section(SectionKey.Skills, SectionGroup.Character),
        section(SectionKey.Quests, SectionGroup.Progress),
        section(SectionKey.Map, SectionGroup.Plan),
        section(SectionKey.Settings, SectionGroup.Plan)
      )).map(_.map(_.key)) shouldBe List(
        List(SectionKey.Items, SectionKey.Skills),
        List(SectionKey.Quests),
        List(SectionKey.Map, SectionKey.Settings)
      )
    }

    "has no groups without sections" in {
      SectionRail.grouped(List.empty) shouldBe List.empty
    }
  }
}
