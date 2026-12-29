package com.leagueplans.ui.model.player.shop

import com.leagueplans.common.model.{Item, Shop, ShopMode, ShopRefresh}
import com.leagueplans.ui.model.plan.Effect.BuyFromShop
import com.leagueplans.ui.model.player.item.Depository
import com.leagueplans.ui.model.player.league.LeagueStatus
import com.leagueplans.ui.model.player.shop.Purchases.Unavailable
import com.leagueplans.ui.model.player.shop.TestShops.*
import com.leagueplans.ui.model.player.skill.Stats
import com.leagueplans.ui.model.player.{GridStatus, Player}
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class PurchasesTest extends AnyFreeSpec with Matchers {
  private val inventory = Depository.Kind.Inventory

  private def holding(contents: (Item, Int)*): Player =
    Player(
      Stats(),
      Map(inventory -> Depository(contents.map((item, n) => (item.id, false) -> n).toMap, inventory)),
      Set.empty,
      Set.empty,
      LeagueStatus(0, Set.empty, Set.empty),
      GridStatus(Set.empty)
    )

  private def after(player: Player, buy: BuyFromShop, purchases: Purchases = purchases): Map[Item.ID, Int] =
    purchases(player, buy).get(inventory).contents.map { case ((item, _), n) => item -> n }

  "Purchases" - {
    "takes the cost from the inventory and adds the item to it, unnoted" in {
      purchases(holding(coins -> 100), buy(knife, 12)).get(inventory).contents shouldBe
        Map((coins.id, false) -> 10, (knife.id, false) -> 12)
    }

    "takes the last of the currency away" in {
      after(holding(coins -> 90), buy(knife, 12)) shouldBe Map(knife.id -> 12)
    }

    "pays with notes first, then with the items themselves" in {
      def after(notes: Int, unnoted: Int) = {
        val contents = Map((logs.id, true) -> notes, (logs.id, false) -> unnoted).filter(_._2 > 0)
        val player = holding().copy(depositories = Map(inventory -> Depository(contents, inventory)))
        (purchasesForLogs(player, buy(knife, 1)).get(inventory).contents, purchasesForLogs.shortfall(player, buy(knife, 1)))
      }
      val bought = (knife.id, false) -> 1
      after(notes = 310, unnoted = 5) shouldBe (Map((logs.id, true) -> 10, (logs.id, false) -> 5, bought), Map.empty)
      after(notes = 290, unnoted = 15) shouldBe (Map((logs.id, false) -> 5, bought), Map.empty)
      after(notes = 0, unnoted = 300) shouldBe (Map(bought), Map.empty)
      after(notes = 280, unnoted = 15) shouldBe (Map(bought), Map(logs.id -> 5L))
    }

    "takes each item of a price in several" in {
      after(holding(bark -> 10, coins -> 100), buy(basket, 3)) shouldBe Map(bark.id -> 4, coins.id -> 70, basket.id -> 3)
    }

    "takes nothing for points" in {
      after(holding(coins -> 5), buy(helmet, 1)) shouldBe Map(coins.id -> 5, helmet.id -> 1)
    }

    "without enough to pay" - {
      "takes what there is, and still adds the items" in {
        after(holding(coins -> 50), buy(knife, 12)) shouldBe Map(knife.id -> 12)
      }

      "says how much more it costs" in {
        purchases.shortfall(holding(coins -> 50), buy(knife, 12)) shouldBe Map(coins.id -> 40L)
        purchases.shortfall(holding(coins -> 90), buy(knife, 12)) shouldBe empty
        purchases.shortfall(holding(bark -> 1), buy(basket, 1)) shouldBe Map(bark.id -> 1L, coins.id -> 10L)
      }

      "says so for a cost of more than a stack holds" in {
        purchases.shortfall(holding(), buy(rope, Int.MaxValue)) shouldBe Map(coins.id -> 3L * Int.MaxValue)
      }
    }

    "charges for how the player buys" in {
      after(holding(coins -> 100), buy(knife, 5).copy(perRefresh = Some(1))) shouldBe Map(coins.id -> 65, knife.id -> 5)
      // 2 are left on arrival, at 8 each
      after(holding(coins -> 100), buy(knife, 2).copy(arrivalStock = Some(2))) shouldBe Map(coins.id -> 84, knife.id -> 2)
    }

    "charges for a whole bundle when asked for part of one" in {
      after(holding(coins -> 100), buy(feather, 150)) shouldBe Map(coins.id -> 90, feather.id -> 150)
    }

    "follows a shop that was replaced" in {
      after(holding(coins -> 7), buy(knife, 1).copy(shop = replaced)) shouldBe Map(knife.id -> 1)
    }

    "takes nothing for what isn't sold, but still adds it" in {
      after(holding(coins -> 7), buy(knife, 1).copy(shop = gone)) shouldBe Map(coins.id -> 7, knife.id -> 1)
      after(holding(coins -> 7), buy(logs, 1)) shouldBe Map(coins.id -> 7, logs.id -> 1)
      after(holding(coins -> 7), buy(skull, 1)) shouldBe Map(coins.id -> 7, skull.id -> 1)
    }

    "says why something isn't sold" in {
      purchases.terms(gone, knife.id) shouldBe Left(Unavailable.NoSuchShop)
      purchases.terms(shop.id, logs.id) shouldBe Left(Unavailable.NotSold(shop))
      purchases.terms(shop.id, skull.id) shouldBe Left(Unavailable.OtherModes(shop))
    }

    "counts the shops that sell an item in the game mode, not their stock tables" in {
      val gloves = shop.copy(id = Shop.ID(10), label = Some("Gloves"))
      val other = shop.copy(id = Shop.ID(11), pageID = 2, lines = shop.lines.filter(_.item == knife.id))
      val purchases = TestShops.purchases.copy(shops = Shops(List(shop, gloves, other)))
      purchases.shopsSelling(knife.id) shouldBe 2
      purchases.shopsSelling(rope.id) shouldBe 1
      purchases.shopsSelling(skull.id) shouldBe 0
    }

    "puts the game mode's own terms ahead of the usual ones" in {
      val gridMaster = Purchases(shops, ShopRefresh.Click, Some(ShopMode.GridMaster))
      after(holding(coins -> 3), buy(rope, 1)) shouldBe Map(rope.id -> 1)
      after(holding(coins -> 3), buy(rope, 1), gridMaster) shouldBe Map(coins.id -> 2, rope.id -> 1)
      // It sells everything else as usual
      after(holding(coins -> 7), buy(knife, 1), gridMaster) shouldBe Map(knife.id -> 1)
    }
  }
}
