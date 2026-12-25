package com.leagueplans.ui.dom.planning.player.item.card

import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class ItemCardPartsTest extends AnyFreeSpec with Matchers {
  "ItemCardParts" - {
    "says why an amount can't be used" in {
      ItemCardParts.amountProblem("3b") shouldBe Some("A stack can hold at most 2,147,483,647.")
      List("0", "-5", "lots").foreach(text =>
        withClue(text)(ItemCardParts.amountProblem(text) shouldBe Some("Type an amount from 1, such as 250 or 1.5k, or pick one."))
      )
    }

    "finds no problem with an amount that can be used, or with an empty box" in {
      List("250", "1.5k", "max", "all", "", " ").foreach(text => withClue(text)(ItemCardParts.amountProblem(text) shouldBe None))
    }
  }
}
