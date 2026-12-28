package com.leagueplans.ui.dom.planning.details

import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class RowSelectionFollowTest extends AnyFreeSpec with Matchers {
  "follow" - {
    "finds where a row was moved to" in {
      RowSelection.follow(0, before = List("a", "b", "c"), after = List("b", "c", "a")) shouldBe Some(2)
      RowSelection.follow(1, before = List("a", "b", "c"), after = List("b", "c", "a")) shouldBe Some(0)
    }

    "finds a row after others are added or deleted before it" in {
      RowSelection.follow(1, before = List("a", "b"), after = List("b")) shouldBe Some(0)
      RowSelection.follow(1, before = List("a", "b"), after = List("c", "a", "b")) shouldBe Some(2)
    }

    "tells equal rows apart" in {
      RowSelection.follow(2, before = List("a", "b", "a"), after = List("a", "a", "b")) shouldBe Some(1)
      RowSelection.follow(0, before = List("a", "b", "a"), after = List("a", "a", "b")) shouldBe Some(0)
    }

    "keeps to a row that's edited where it is" in {
      RowSelection.follow(1, before = List("a", "b"), after = List("a", "c")) shouldBe Some(1)
      RowSelection.follow(0, before = List("a", "a"), after = List("b", "a")) shouldBe Some(0)
    }

    "finds nothing if the row has gone" in {
      RowSelection.follow(0, before = List("a", "b"), after = List("b")) shouldBe None
      RowSelection.follow(0, before = List("a"), after = List.empty) shouldBe None
    }

    "finds the row that an edited row was merged into" in {
      RowSelection.follow(2, before = List("30 xp", "move", "20 xp", "quest"), after = List("60 xp", "move", "quest")) shouldBe Some(0)
      RowSelection.follow(0, before = List("30 xp", "move", "20 xp"), after = List("move", "50 xp")) shouldBe Some(1)
    }

    "finds nothing if the row has gone, and those around it were merged" in {
      RowSelection.follow(1, before = List("30 xp", "move", "20 xp"), after = List("50 xp")) shouldBe None
    }
  }
}
