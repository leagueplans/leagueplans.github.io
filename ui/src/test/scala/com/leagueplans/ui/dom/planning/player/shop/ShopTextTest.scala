package com.leagueplans.ui.dom.planning.player.shop

import com.leagueplans.common.model.{Shop, ShopCurrency, ShopRefresh}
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
  }
}
