package com.leagueplans.ui.dom.planning.player.item.bank

import com.leagueplans.ui.model.player.item.Depository
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class AddResultsTest extends AnyFreeSpec with Matchers {
  "summary" - {
    "names the place that items will be added to" in {
      AddResults.summary(4, Depository.Kind.Inventory) shouldBe "Add to the inventory: 4 items match."
      AddResults.summary(4, Depository.Kind.Bank) shouldBe "Add to the bank: 4 items match."
      AddResults.summary(1, Depository.Kind.Bank) shouldBe "Add to the bank: 1 item matches."
    }

    "says when only some of the matches are shown" in {
      AddResults.summary(98, Depository.Kind.Bank) shouldBe "Add to the bank: 98 items match, showing the first 30."
    }

    "says when nothing matches" in {
      AddResults.summary(0, Depository.Kind.Inventory) shouldBe "No items match."
    }
  }
}
