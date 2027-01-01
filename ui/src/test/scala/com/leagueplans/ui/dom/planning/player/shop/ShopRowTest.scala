package com.leagueplans.ui.dom.planning.player.shop

import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class ShopRowTest extends AnyFreeSpec with Matchers {
  "ShopRow" - {
    "shows every item if they fit" in {
      ShopRow.fitting(items = 10, width = 314) shouldBe 10
    }

    "leaves room to say how many more there are" in {
      ShopRow.fitting(items = 11, width = 314) shouldBe 7
    }

    "always shows an item, and never more than 24" in {
      ShopRow.fitting(items = 11, width = 0) shouldBe 1
      ShopRow.fitting(items = 25, width = 2000) shouldBe 24
      ShopRow.fitting(items = 24, width = 2000) shouldBe 24
    }
  }
}
