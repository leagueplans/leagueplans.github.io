package com.leagueplans.ui.model.player.shop

import com.leagueplans.common.model.{Item, ShopLine, ShopRefresh}
import com.leagueplans.ui.model.plan.Effect.BuyFromShop
import com.leagueplans.ui.model.player.item.Depository
import com.leagueplans.ui.model.player.league.LeagueStatus
import com.leagueplans.ui.model.player.shop.PurchaseDraft.Shelf
import com.leagueplans.ui.model.player.shop.TestShops.*
import com.leagueplans.ui.model.player.skill.Stats
import com.leagueplans.ui.model.player.{GridStatus, Player}
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class PurchaseDraftTest extends AnyFreeSpec with Matchers {
  private val inventory = Depository.Kind.Inventory
  private val byID: Item.ID => Item = items.map(item => item.id -> item).toMap

  private def holding(contents: (Item, Int)*): Player =
    Player(
      Stats(),
      Map(inventory -> Depository(contents.map((item, n) => (item.id, false) -> n).toMap, inventory)),
      Set.empty,
      Set.empty,
      LeagueStatus(0, Set.empty, Set.empty),
      GridStatus(Set.empty)
    )

  private def line(item: Item): ShopLine =
    shop.lines.find(_.item == item.id).get

  private def draft(item: Item, amount: Int, existing: Option[BuyFromShop] = None, refresh: ShopRefresh = ShopRefresh.World) =
    PurchaseDraft(shop.id, line(item), refresh, amount, existing.flatMap(_.perRefresh), existing.flatMap(_.arrivalStock), existing)

  "PurchaseDraft" - {
    "splits" - {
      "buys as many as it can each time, unless told otherwise" in {
        draft(knife, 12).each shouldBe Some(5)
        draft(knife, 3).each shouldBe Some(3)
        draft(knife, 12).buyingEach(2).each shouldBe Some(2)
        draft(knife, 12).buyingEach(2).effect.perRefresh shouldBe Some(2)
      }

      "isn't tied to a number when buying as many as it can" in {
        draft(knife, 3).buyingEach(3).effect.perRefresh shouldBe None
        draft(knife, 12).buyingEach(50).effect.perRefresh shouldBe None
        draft(knife, 12).arrivingAt(5).effect.arrivalStock shouldBe None
        draft(knife, 12).arrivingAt(2).effect.arrivalStock shouldBe Some(2)
        draft(knife, 12).arrivingAt(2).each shouldBe Some(2)
      }

      "has nothing to choose where the shop never runs out" in {
        draft(basket, 12).each shouldBe None
        draft(basket, 12).takesOwnSplit shouldBe false
      }

      "takes an amount of the player's own, except for clicks" in {
        draft(knife, 12).takesOwnSplit shouldBe true
        draft(knife, 1).takesOwnSplit shouldBe false
        draft(knife, 12, refresh = ShopRefresh.Click).takesOwnSplit shouldBe false
        draft(knife, 12, refresh = ShopRefresh.Click).buyingEach(3).each shouldBe Some(1)
      }
    }

    "adds to a purchase, and prices all of it" in {
      val more = draft(knife, 2, Some(buy(knife, 3)))
      more.effect shouldBe buy(knife, 5)
      more.quote.total.values.sum shouldBe 38
    }

    "rounds up to an amount that the shop sells" in {
      draft(feather, 1).wholeAmount shouldBe 100
      draft(feather, 200).wholeAmount shouldBe 200
      draft(feather, Int.MaxValue).wholeAmount shouldBe 2147483600
    }

    "room" - {
      "is unlimited for a stack" in {
        draft(feather, 5000).room(holding(coins -> 1000), purchases, byID) shouldBe None
      }

      "counts a slot for each item that doesn't stack" in {
        draft(knife, 27).room(holding(coins -> 1000), purchases, byID) shouldBe None
        draft(knife, 40).room(holding(coins -> 1000), purchases, byID) shouldBe Some(27)
        draft(knife, 1).room(holding(coins -> 1000, logs -> 27), purchases, byID) shouldBe Some(0)
      }

      "counts the slot that's freed by spending the last of a currency" in {
        draft(knife, 1).room(holding(coins -> 7, logs -> 27), purchases, byID) shouldBe None
      }

      "counts the slot that's freed by spending the last of a currency's notes" in {
        def room(notes: Int) = {
          val contents = Map((logs.id, true) -> notes, (rope.id, false) -> 27)
          val player = holding().copy(depositories = Map(inventory -> Depository(contents, inventory)))
          PurchaseDraft(shop.id, purchasesForLogs.terms(shop.id, knife.id).toOption.get, ShopRefresh.World, amount = 1, None, None, None)
            .room(player, purchasesForLogs, byID)
        }
        room(notes = 300) shouldBe None
        room(notes = 301) shouldBe Some(0)
      }
    }

    "shelf" - {
      def shelf(bought: Option[BuyFromShop], refresh: ShopRefresh = ShopRefresh.World) =
        PurchaseDraft.shelf(line(knife), bought, refresh)

      "is full before anything's bought" in {
        shelf(None) shouldBe Shelf(Some(5), sold = 0)
        PurchaseDraft.shelf(line(basket), None, ShopRefresh.World) shouldBe Shelf(None, sold = 0)
      }

      "carries on from what the step has bought" in {
        shelf(Some(buy(knife, 1))) shouldBe Shelf(Some(4), sold = 1)
        shelf(Some(buy(knife, 7))) shouldBe Shelf(Some(3), sold = 2)
      }

      "is full again once the player moves on" in {
        shelf(Some(buy(knife, 5))) shouldBe Shelf(Some(5), sold = 0)
        shelf(Some(buy(knife, 4).copy(perRefresh = Some(2)))) shouldBe Shelf(Some(5), sold = 0)
      }

      "starts from the stock on arrival" in {
        shelf(Some(buy(knife, 1).copy(arrivalStock = Some(3)))) shouldBe Shelf(Some(2), sold = 3)
        shelf(Some(buy(knife, 3).copy(arrivalStock = Some(3)))) shouldBe Shelf(Some(3), sold = 2)
      }

      "never changes where a click refreshes the stock" in {
        shelf(Some(buy(knife, 1)), ShopRefresh.Click) shouldBe Shelf(Some(5), sold = 0)
      }
    }
  }
}
