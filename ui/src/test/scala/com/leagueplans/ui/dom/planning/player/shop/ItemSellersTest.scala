package com.leagueplans.ui.dom.planning.player.shop

import com.leagueplans.common.model.{Shop, ShopCurrency, ShopPricing}
import com.leagueplans.ui.dom.planning.player.shop.ItemSellers.Offer
import com.leagueplans.ui.model.player.item.BankSpace
import com.leagueplans.ui.model.player.shop.ShopCatalogue.Seller
import com.leagueplans.ui.model.player.shop.ShopPage
import com.leagueplans.ui.model.player.shop.TestShops.shop
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class ItemSellersTest extends AnyFreeSpec with Matchers {
  private def labelled(labels: Option[String]*): ShopPage =
    ShopPage(1, labels.toList.zipWithIndex.map((label, id) => shop.copy(id = Shop.ID(id), label = label)))

  private def seller(page: ShopPage, tables: Shop*): Seller =
    Seller(page, tables.toList, shop.lines.head)

  "ItemSellers" - {
    "sort" - {
      val page = labelled(None)
      def offer(currency: ShopCurrency, cost: Long, times: Int) =
        Offer(seller(page, page.tables.head), page.tables.head, None, ShopPricing.Quote(List(ShopPricing.Batches(1, Map(currency -> cost / times), times))))
      val coins = ShopCurrency.OfItem(BankSpace.coins)
      val dear = offer(coins, 50, times = 1)
      val cheap = offer(coins, 42, times = 3)
      val points = offer(ShopCurrency.Points("Points"), 1, times = 1)

      "puts the cheapest first, with prices in coins before others" in {
        ItemSellers.sort(List(points, dear, cheap), cheapestFirst = true) shouldBe List(cheap, dear, points)
      }

      "puts the fewest restocks first" in {
        ItemSellers.sort(List(points, cheap, dear), cheapestFirst = false) shouldBe List(dear, cheap, points)
      }
    }

    "note" - {
      "says which stock has the offer, unless all of a shop's does" in {
        val page = labelled(None, Some("Karamja gloves"))
        ItemSellers.note(seller(page, page.tables*)) shouldBe None
        ItemSellers.note(seller(page, page.tables.last)) shouldBe Some("Karamja gloves")
        ItemSellers.note(seller(page, page.tables.head)) shouldBe Some("Usual stock")
      }

      "says from what progress it's sold" in {
        val page = labelled(Some("0 Subquests"), Some("1 Subquest"), Some("2 Subquest"))
        ItemSellers.note(seller(page, page.tables.drop(1)*)) shouldBe Some("From 1 sub-quest done")
      }
    }
  }
}
