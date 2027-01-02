package com.leagueplans.ui.dom.planning.player.shop

import com.leagueplans.common.model.ShopRefresh
import com.leagueplans.ui.dom.planning.player.shop.ShopBuying.Bought
import com.leagueplans.ui.model.plan.Effect
import com.leagueplans.ui.model.player.item.{Depository, ItemRules}
import com.leagueplans.ui.model.player.league.LeagueStatus
import com.leagueplans.ui.model.player.shop.PurchaseDraft
import com.leagueplans.ui.model.player.shop.TestShops.*
import com.leagueplans.ui.model.player.skill.Stats
import com.leagueplans.ui.model.player.{GridStatus, Player}
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class ShopBuyingTest extends AnyFreeSpec with Matchers {
  private val inventory = Depository.Kind.Inventory
  private val first = buy(knife, 3)
  private val other = buy(feather, 100)
  private val draft =
    PurchaseDraft(shop.id, shop.lines.head, ShopRefresh.World, amount = 2, perRefresh = Some(1), arrivalStock = None, Some(first))

  "ShopBuying" - {
    "add" - {
      "replaces the purchase that's added to, with how it's now split up" in {
        ShopBuying.add(List(first, other), draft, Some(Bought(0, first))) shouldBe
          List(first.copy(quantity = 5, perRefresh = Some(1)), other)
      }

      "adds a purchase of its own if there's none to add to, or it's since changed" in {
        val added = first.copy(quantity = 2, perRefresh = Some(1))
        ShopBuying.add(List(other), draft.copy(existing = None), None) shouldBe List(other, added)
        ShopBuying.add(List(other, first), draft, Some(Bought(0, first))) shouldBe List(other, first, added)
        ShopBuying.add(List.empty, draft, Some(Bought(0, first))) shouldBe List(added)
      }
    }

    "works out the player that a purchase applies to" in {
      val before = Player(
        Stats(),
        Map(inventory -> Depository(Map((coins.id, false) -> 100), inventory)),
        Set.empty,
        Set.empty,
        LeagueStatus(0, Set.empty, Set.empty),
        GridStatus(Set.empty)
      )
      val rules = ItemRules(items.map(item => item.id -> item).toMap, purchases)
      val effects = List[Effect](other, Effect.CompleteQuest(1), first)
      ShopBuying.playerAt(2, effects, before, rules).get(inventory).contents shouldBe
        Map((coins.id, false) -> 95, (feather.id, false) -> 100)
    }
  }
}
