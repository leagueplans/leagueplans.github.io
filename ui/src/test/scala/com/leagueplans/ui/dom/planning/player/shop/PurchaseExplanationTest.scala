package com.leagueplans.ui.dom.planning.player.shop

import com.leagueplans.common.model.ShopLine.Pricing
import com.leagueplans.common.model.{ShopCurrency, ShopRefresh}
import com.leagueplans.ui.model.player.Cache
import com.leagueplans.ui.model.player.shop.TestShops.*
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class PurchaseExplanationTest extends AnyFreeSpec with Matchers {
  // Prices in coins don't look anything up
  private val cache: Cache = null
  private val knives = shop.lines.head

  "PurchaseExplanation" - {
    "says how the price rises, how many cost the same, and what takes the price back" in {
      PurchaseExplanation(knives, arrivalStock = None, ShopRefresh.World, cache) shouldBe List(
        "Each item bought adds 3% of the item's value to the price.",
        "Prices are rounded down, so the first 2 from a full shop are 7 gp each.",
        "Hopping worlds restocks the shop, which takes the price back to 7 gp."
      )
    }

    "says what the price starts from in a shop that isn't full" in {
      PurchaseExplanation(knives, arrivalStock = Some(1), ShopRefresh.World, cache).slice(2, 4) shouldBe List(
        "With 1 of 5 left when you arrive, the first costs 8 gp.",
        "Hopping worlds restocks the shop, which takes the price back to 8 gp."
      )
    }

    "ignores the stock on arrival where the shop's always full" in {
      PurchaseExplanation(knives, arrivalStock = Some(1), ShopRefresh.Click, cache).last shouldBe
        "Every click restocks the shop, which takes the price back to 7 gp."
    }

    "says when the price never changes" in {
      PurchaseExplanation(knives.copy(stock = None), None, ShopRefresh.World, cache) should have size 1
      PurchaseExplanation(knives.copy(pricing = shop.lines(1).pricing), None, ShopRefresh.World, cache).head shouldBe
        "The price never changes, however many you buy."
    }

    "counts how many cost as little as the first" in {
      val currency = ShopCurrency.OfItem(coins.id)
      PurchaseExplanation.sameAtFirst(Pricing.Rising(currency, value = 200, markup = 1000, rise = 20), stock = 3) shouldBe 1
      PurchaseExplanation.sameAtFirst(Pricing.Rising(currency, value = 1, markup = 1000, rise = 1), stock = 30) shouldBe 30
    }
  }
}
