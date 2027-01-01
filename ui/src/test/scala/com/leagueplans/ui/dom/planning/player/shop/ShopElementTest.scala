package com.leagueplans.ui.dom.planning.player.shop

import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class ShopElementTest extends AnyFreeSpec with Matchers {
  "ShopElement" - {
    "tells apart locations with the same name" in {
      ShopElement.numbered(List("Varrock", "Catherby", "Varrock")) shouldBe List("Varrock (1)", "Catherby", "Varrock (2)")
    }
  }
}
