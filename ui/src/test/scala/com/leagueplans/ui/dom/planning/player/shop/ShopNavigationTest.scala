package com.leagueplans.ui.dom.planning.player.shop

import com.leagueplans.common.model.{Item, Shop}
import com.leagueplans.ui.dom.planning.player.shop.ShopNavigation.View
import com.leagueplans.ui.model.player.shop.{ShopPage, ShopSearch}
import com.leagueplans.ui.model.player.shop.TestShops.shop
import com.raquo.airstream.core.Signal
import com.raquo.airstream.ownership.ManualOwner
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class ShopNavigationTest extends AnyFreeSpec with Matchers {
  private def now[T](signal: Signal[T]): T = {
    val owner = ManualOwner()
    try signal.observe(using owner).now() finally owner.killSubscriptions()
  }

  "ShopNavigation" - {
    "goes back through the pages as they were left" in {
      val navigation = ShopNavigation()
      navigation.search("axe")
      navigation.open(View.SellersOf(Item.ID(1)))
      now(navigation.current).amount.set("500")
      navigation.open(View.OfShop(3))
      navigation.back()
      now(navigation.current).view shouldBe View.SellersOf(Item.ID(1))
      now(navigation.current).amount.now() shouldBe "500"
      navigation.back()
      navigation.back()
      now(navigation.current).view shouldBe View.Home
      now(navigation.query) shouldBe "axe"
      now(navigation.previous) shouldBe None
    }

    "keeps the map while a search is corrected, but not for a new one" in {
      val navigation = ShopNavigation()
      navigation.search("cat")
      now(navigation.current).showsMap.set(true)
      navigation.search("catherby")
      now(navigation.current).showsMap.now() shouldBe true
      navigation.search("varrock")
      now(navigation.current).showsMap.now() shouldBe false
    }

    "opens an item's sellers once, however often they're asked for" in {
      val navigation = ShopNavigation()
      navigation.openSellers(Item.ID(1), 5)
      navigation.openSellers(Item.ID(1), 20)
      now(navigation.current).amount.now() shouldBe "20"
      navigation.back()
      now(navigation.current).view shouldBe View.Home
    }

    "opens an item's card with its shop, once" in {
      val navigation = ShopNavigation()
      navigation.openAt(3, Item.ID(1), Some(500))
      now(navigation.current).view shouldBe View.OfShop(3)
      navigation.takeCard(Item.ID(2)) shouldBe None
      navigation.takeCard(Item.ID(1)) shouldBe Some(Some(500))
      navigation.takeCard(Item.ID(1)) shouldBe None
    }

    "compares sellers for the amount that was being bought" in {
      val navigation = ShopNavigation()
      navigation.openSellers(Item.ID(1), 12)
      now(navigation.current).view shouldBe View.SellersOf(Item.ID(1))
      now(navigation.current).amount.now() shouldBe "12"
    }

    "picks stock that sells an item, unless that depends on the player's progress" in {
      val usual = shop.copy(id = Shop.ID(1), label = None)
      val other = shop.copy(id = Shop.ID(2), label = Some("Ring of Charos"))
      val page = ShopPage(1, List(usual, other))
      val navigation = ShopNavigation()
      navigation.chooseStockWith(page, _ => true)
      now(navigation.stockOf(page)) shouldBe Some(usual)
      navigation.chooseStockWith(page, _ == other)
      now(navigation.stockOf(page)) shouldBe Some(other)

      val byProgress = ShopPage(2, List(other.copy(label = Some("1 Subquest")), other.copy(label = Some("2 Subquests"))))
      navigation.chooseStockWith(byProgress, _ => true)
      now(navigation.stockOf(byProgress)) shouldBe None
    }

    "leaves the page for the results when something is typed" in {
      val navigation = ShopNavigation()
      navigation.open(View.OfShop(3))
      navigation.search("a")
      now(navigation.current).view shouldBe View.Home
      now(navigation.previous) shouldBe None
    }

    "keeps the picked tab only while the same search is typed" in {
      val navigation = ShopNavigation()
      navigation.search("cat")
      navigation.resultTab.set(Some(ShopSearch.Tab.Kind))
      navigation.search("cath")
      navigation.resultTab.now() shouldBe Some(ShopSearch.Tab.Kind)
      navigation.search("axe")
      navigation.resultTab.now() shouldBe None
    }

    "starts on the location that was searched for" in {
      val page = ShopPage(1, List(shop.copy(locations = List("Varrock", "Catherby").map(Shop.Location(_, None, None)))))
      val navigation = ShopNavigation()
      now(navigation.locationOf(page)) shouldBe 0
      navigation.search("cath")
      now(navigation.locationOf(page)) shouldBe 1
      navigation.chooseLocation(page, 0)
      now(navigation.locationOf(page)) shouldBe 0
    }

    "shows the stock that was picked, or else the usual one" in {
      val other = shop.copy(id = Shop.ID(9), label = Some("Gloves"))
      val page = ShopPage(1, List(shop, other))
      val navigation = ShopNavigation()
      now(navigation.stockOf(page)) shouldBe Some(shop)
      navigation.chooseStock(page, other.id)
      now(navigation.stockOf(page)) shouldBe Some(other)
      now(navigation.stockOf(ShopPage(2, List(other, other)))) shouldBe None
    }

    "keeps the location and the stock together where each stall has its own" in {
      def stall(id: Int, label: String) =
        shop.copy(
          id = Shop.ID(id),
          label = Some(label),
          locations = List(Shop.Location("Ardougne", None, Some(Shop.Point(id, 0, plane = 0))))
        )
      val (east, west) = (stall(1, "east"), stall(2, "west"))
      val page = ShopPage(1, List(east, west))
      val navigation = ShopNavigation()
      now(navigation.stockOf(page)) shouldBe Some(east)
      now(navigation.locationOf(page)) shouldBe 0
      navigation.chooseStock(page, west.id)
      now(navigation.locationOf(page)) shouldBe 1
      navigation.chooseLocation(page, 0)
      now(navigation.stockOf(page)) shouldBe Some(east)
      navigation.chooseStock(page, west.id)
      now(navigation.locationOf(page)) shouldBe 1
    }
  }
}
