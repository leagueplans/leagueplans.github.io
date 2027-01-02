package com.leagueplans.ui.model.player.shop

import com.leagueplans.common.model.{Item, ShopLine, ShopRefresh}
import com.leagueplans.ui.model.player.shop.TestShops.*
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class PurchaseSplitsTest extends AnyFreeSpec with Matchers {
  private def line(item: Item): ShopLine =
    shop.lines.find(_.item == item.id).get

  private def suggested(quantity: Int, refresh: ShopRefresh = ShopRefresh.World, arrivalStock: Option[Int] = None): List[(Int, Long)] =
    PurchaseSplits.suggested(line(knife), quantity, arrivalStock, refresh)
      .map(split => (split.perRefresh, split.quote.total.values.sum))

  "PurchaseSplits" - {
    "suggests from the fewest refreshes to the cheapest" in {
      suggested(12) shouldBe List((5, 90L), (1, 84L))
    }

    "leaves out splits that cost no less" in {
      // The first two knives both cost 7
      suggested(2) shouldBe List((2, 14L))
      suggested(1) shouldBe List((1, 7L))
    }

    "keeps the quickest and the cheapest when there are too many" in {
      val stocked = line(knife).copy(stock = Some(60))
      def perRefresh(quantity: Int): List[Int] =
        PurchaseSplits.suggested(stocked, quantity, None, ShopRefresh.World).map(_.perRefresh)

      perRefresh(25) shouldBe List(25, 10, 5, 1)
      perRefresh(50) shouldBe List(50, 25, 10, 1)
      perRefresh(100) shouldBe List(60, 50, 25, 1)
    }

    "starts from the stock on arrival, where that counts" in {
      suggested(12, arrivalStock = Some(2)).map(_._1).head shouldBe 2
      suggested(12, ShopRefresh.Reopen, arrivalStock = Some(2)).map(_._1).head shouldBe 5
    }

    "suggests none where the shop never runs out" in {
      PurchaseSplits.canMatter(line(basket)) shouldBe false
      PurchaseSplits.suggested(line(basket), 12, None, ShopRefresh.World) shouldBe empty
    }

    "never suggests more than a click can buy" in {
      PurchaseSplits.most(line(knife).copy(stock = Some(1000)), None, ShopRefresh.Click) shouldBe Some(50)
      PurchaseSplits.most(line(knife), None, ShopRefresh.Click) shouldBe Some(5)
    }

    "only suggests what a click can buy" in {
      PurchaseSplits.suggested(line(knife).copy(stock = Some(30)), 100, None, ShopRefresh.Click).map(_.perRefresh) shouldBe List(30, 10, 5, 1)
      PurchaseSplits.suggested(line(knife).copy(stock = Some(30)), 7, None, ShopRefresh.Click).map(_.perRefresh) shouldBe List(5, 1)
    }

    "counts items rather than bundles" in {
      val stocked = line(feather).copy(stock = Some(3))
      PurchaseSplits.most(stocked, None, ShopRefresh.World) shouldBe Some(300)
      PurchaseSplits.suggested(stocked, 500, None, ShopRefresh.World).map(_.perRefresh) shouldBe List(300)
    }
  }
}
