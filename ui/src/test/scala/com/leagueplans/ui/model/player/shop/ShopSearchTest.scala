package com.leagueplans.ui.model.player.shop

import com.leagueplans.common.model.{Item, Shop}
import com.leagueplans.ui.model.player.shop.ShopSearch.{Match, Tab}
import com.leagueplans.ui.model.player.shop.TestShops.*
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class ShopSearchTest extends AnyFreeSpec with Matchers {
  "ShopSearch" - {
    "matching" - {
      def matching(text: String, query: String) = ShopSearch.matching(text, query)

      "puts closer matches first" in {
        matching("Pubs", "pub") shouldBe Some(Match.Whole)
        matching("Rune axe", "axe") shouldBe Some(Match.WholeWord)
        matching("Catherby", "cat") shouldBe Some(Match.WordStart)
        matching("Bronze pickaxe", "axe") shouldBe Some(Match.InsideWord)
      }

      "takes the closest of several" in {
        matching("Pickaxe or axe", "axe") shouldBe Some(Match.WholeWord)
      }

      "only looks inside words from three letters" in {
        matching("Knife", "fe") shouldBe None
        matching("Knife", "nif") shouldBe Some(Match.InsideWord)
      }

      "takes an apostrophe as part of a word, however it's typed" in {
        matching("Bob's Brilliant Axes", "bob’s") shouldBe Some(Match.WholeWord)
        matching("Bob's Brilliant Axes", "s b") shouldBe Some(Match.InsideWord)
      }

      "finds nothing for an empty search" in {
        matching("Knife", " ") shouldBe None
      }
    }

    "for shops" - {
      def at(place: String, region: String) = List(Shop.Location(place, Some(region), point = None))
      val catherby = shop.copy(id = Shop.ID(1), pageID = 1, name = "Fishing Hut", kinds = List("Fishing"), locations = at("Catherby", "Kandarin"))
      val pub = shop.copy(id = Shop.ID(2), pageID = 2, name = "The Knife and Fork", kinds = List("Pubs"), locations = at("Varrock", "Misthalin"))
      val catalogue = ShopCatalogue(purchases.copy(shops = Shops(List(catherby, pub))))
      val search = ShopSearch(catalogue, items.map(item => item.id -> item).toMap)
      def names(query: String, tab: Tab) = search(query).shops(tab).map(_.name)

      "finds them by name, location, region, and kind" in {
        names("hut", Tab.Name) shouldBe Vector("Fishing Hut")
        names("catherby", Tab.Location) shouldBe Vector("Fishing Hut")
        names("misthalin", Tab.Location) shouldBe Vector("The Knife and Fork")
        names("pub", Tab.Kind) shouldBe Vector("The Knife and Fork")
        // One shop can match in several ways
        names("fishing", Tab.Name) shouldBe names("fishing", Tab.Kind)
      }

      "finds the items they sell, and no others" in {
        search("knife").items shouldBe Vector(knife)
        search("logs").items shouldBe empty
        search("log").items shouldBe Vector(basket)
      }

      "puts items that more shops sell first, among equal matches" in {
        val rareKnife = knife.copy(id = Item.ID(990), name = "Odd knife")
        val oftenKnife = knife.copy(id = Item.ID(991), name = "Very common knife")
        def selling(shop: Shop, items: Item*) =
          shop.copy(lines = items.toVector.map(item => shop.lines.head.copy(item = item.id)))
        val knives = ShopCatalogue(purchases.copy(shops = Shops(List(selling(catherby, oftenKnife), selling(pub, rareKnife, oftenKnife)))))
        ShopSearch(knives, List(rareKnife, oftenKnife).map(item => item.id -> item).toMap)("knife").items shouldBe
          Vector(oftenKnife, rareKnife)
      }

      "opens on the closest match, or the first tab of several" in {
        search("knife").closest shouldBe Tab.Items
        search("catherby").closest shouldBe Tab.Location
        search("pub").closest shouldBe Tab.Kind
        search("hut").closest shouldBe Tab.Name
      }

      "says when nothing matches" in {
        search("zzz").isEmpty shouldBe true
        search("hut").isEmpty shouldBe false
      }
    }
  }
}
