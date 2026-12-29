package com.leagueplans.scraper.dumper.shops

import com.leagueplans.scraper.wiki.model.{ShopOwner, ShopTrade}
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class ShopTradesTest extends AnyFreeSpec with Matchers {
  private def trade(facilities: String*): ShopTrade =
    ShopTrade(facilities.toList, "Knife", Some(1), List.empty)

  private val shops = List("Fancy Clothes Store", "Pellem's Fur Store")
  private val owners = List(ShopOwner("Pellem's Fur Store", List("Pellem")), ShopOwner("Closed Shop", List("Bob")))

  "ShopTrades" - {
    "finds the shop that a trade names, or whose owner it names" in {
      val named = trade("Fancy clothes store")
      val owned = trade("Pellem")
      ShopTrades.byShop(List(named, owned, trade("Anvil"), trade("Bob"), trade()), shops, owners) shouldBe
        Map("Fancy Clothes Store" -> List(named), "Pellem's Fur Store" -> List(owned))
    }

    "gives a trade to a shop once, even if it's named twice" in {
      val both = trade("Pellem", "Pellem's Fur Store")
      ShopTrades.byShop(List(both), shops, owners) shouldBe Map("Pellem's Fur Store" -> List(both))
    }

    "knows what's made from another item" in {
      ShopTrades.isMadeFromAnother("Forestry hat") shouldBe true
      ShopTrades.isMadeFromAnother("Lumberjack hat") shouldBe false
    }
  }
}
