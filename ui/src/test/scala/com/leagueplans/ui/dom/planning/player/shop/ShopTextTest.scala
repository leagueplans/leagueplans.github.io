package com.leagueplans.ui.dom.planning.player.shop

import com.leagueplans.common.model.{Shop, ShopCurrency, ShopPricing, ShopRefresh}
import com.leagueplans.ui.model.player.shop.ShopPage
import com.leagueplans.ui.model.player.shop.TestShops.shop
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class ShopTextTest extends AnyFreeSpec with Matchers {
  private def in(names: String*): ShopPage =
    ShopPage(1, List(shop.copy(locations = names.toList.map(Shop.Location(_, Some("Kandarin"), None)))))

  "ShopText" - {
    "lists up to three locations" in {
      ShopText.locations(in("Catherby")) shouldBe ShopText.Locations("Catherby", None)
      ShopText.locations(in("A", "B", "C"), "b") shouldBe ShopText.Locations("A, B, and C", None)
    }

    "counts more than three, naming up to two that match a search" in {
      val page = in("Catherby", "Port Khazard", "Port Piscarilius", "Port Sarim")
      ShopText.locations(page) shouldBe
        ShopText.Locations("4 locations", Some(List("Catherby", "Port Khazard", "Port Piscarilius", "Port Sarim")))
      ShopText.locations(page, "cat").text shouldBe "Catherby and 3 other locations"
      ShopText.locations(page, "port") shouldBe
        ShopText.Locations("Port Khazard, Port Piscarilius, and 2 other locations", Some(List("Port Khazard", "Port Piscarilius", "Port Sarim", "Catherby")))
    }

    "gives the region if that's what matches" in {
      ShopText.locations(in("Catherby"), "kand").text shouldBe "Kandarin · Catherby"
    }

    "words how often a shop restocks" in {
      ShopText.restockTime(100) shouldBe "minute"
      ShopText.restockTime(400) shouldBe "4 minutes"
      ShopText.restockTime(10) shouldBe "6 seconds"
      ShopText.restockTime(12) shouldBe "7.2 seconds"
      ShopText.restockTime(150) shouldBe "1 minute 30 seconds"
      ShopText.restockTime(6000) shouldBe "hour"
      ShopText.restockTime(250000000) shouldBe "1,736 days"
    }

    "keeps the names of points" in {
      ShopText.points(ShopCurrency.Points("Points")) shouldBe "points"
      ShopText.points(ShopCurrency.Points("NMZ")) shouldBe "NMZ points"
      ShopText.points(ShopCurrency.Points("Zeal Tokens")) shouldBe "Zeal Tokens"
    }

    "gives a price rise as a percentage" in {
      ShopText.percent(1) shouldBe "0.1"
      ShopText.percent(30) shouldBe "3"
      ShopText.priceRise(shop.lines.filter(_.stock.isEmpty)) shouldBe ("Price", "never changes")
    }

    "counts how many times a shop is needed" in {
      ShopText.times(1, ShopRefresh.World) shouldBe "1 world"
      ShopText.times(3, ShopRefresh.Click) shouldBe "3 clicks"
      ShopText.times(1, ShopRefresh.Reopen) shouldBe "opened once"
      ShopText.times(3, ShopRefresh.Reopen) shouldBe "opened 3 times"
    }

    "uneven" - {
      def quote(refresh: ShopRefresh, quantity: Int, stock: Int = 5) =
        ShopPricing.quote(shop.lines.head.copy(stock = Some(stock)), quantity, None, None, refresh)

      "says how many the last has" in {
        ShopText.uneven(quote(ShopRefresh.World, 12), ShopRefresh.World) shouldBe Some("last has 2")
        ShopText.uneven(quote(ShopRefresh.World, 10), ShopRefresh.World) shouldBe None
      }

      "lists clicks, counting them if there are many" in {
        ShopText.uneven(quote(ShopRefresh.Click, 17, stock = 10), ShopRefresh.Click) shouldBe Some("10, 5, 1, 1")
        ShopText.uneven(quote(ShopRefresh.Click, 107, stock = 10), ShopRefresh.Click) shouldBe Some("10 × 10, 5, 2 × 1")
        ShopText.uneven(quote(ShopRefresh.Click, 20, stock = 10), ShopRefresh.Click) shouldBe None
      }
    }

    "says what the player does to buy everything" in {
      def quote(refresh: ShopRefresh, quantity: Int, stock: Int = 5) =
        ShopPricing.quote(shop.lines.head.copy(stock = Some(stock)), quantity, None, None, refresh)

      ShopText.afterEach(quote(ShopRefresh.World, 12), ShopRefresh.World) shouldBe "a world, 3 worlds, the last 2"
      ShopText.afterEach(quote(ShopRefresh.World, 10), ShopRefresh.World) shouldBe "a world, 2 worlds"
      ShopText.afterEach(quote(ShopRefresh.World, 5), ShopRefresh.World) shouldBe "a world"
      ShopText.afterEach(quote(ShopRefresh.Reopen, 12), ShopRefresh.Reopen) shouldBe "a time, opened 3 times, the last 2"
      ShopText.afterEach(quote(ShopRefresh.Reopen, 5), ShopRefresh.Reopen) shouldBe "each time you open the shop"

      ShopText.clicks(quote(ShopRefresh.Click, 12)) shouldBe "In 4 clicks: 5, 5, 1, and 1"
      ShopText.clicks(quote(ShopRefresh.Click, 10)) shouldBe "In 2 clicks of 5"
      ShopText.clicks(quote(ShopRefresh.Click, 5)) shouldBe "In 1 click"
      ShopText.clicks(quote(ShopRefresh.Click, 107, stock = 10)) shouldBe "In 13 clicks: 10 × 10, 5, and 2 × 1"
    }

    "says how to buy more than there's room for" in {
      ShopText.noRoom(40, 27) shouldBe
        "Your inventory has room for 27 of these 40. To buy them all, bank the first 27, then buy the rest in another step."
      ShopText.noRoom(500, 27) shouldBe
        "Your inventory has room for 27 of these 500. To buy them all, use a step that buys 27 and banks them, and repeat it."
      ShopText.noRoom(3, 1) should endWith("use a step that buys 1 and banks the item, and repeat it.")
      ShopText.noRoom(3, 0) shouldBe "Your inventory is full. Make room before buying this."
    }
  }
}
