package com.leagueplans.ui.dom.planning.details

import cats.data.NonEmptyList
import com.leagueplans.common.model.{InfoboxKey, Item, Shop, Skill}
import com.leagueplans.ui.model.plan.{Effect, ExpTarget, ItemChange, ItemQuantity, Requirement}
import com.leagueplans.ui.model.player.Cache
import com.leagueplans.ui.model.player.item.Depository.Kind
import com.leagueplans.ui.model.player.skill.{Exp, Level}
import org.scalatest.Assertion
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class RowSummaryTest extends AnyFreeSpec with Matchers {
  private val ore =
    Item(
      Item.ID(1), gameID = None, "Iron ore", "Can be smelted.", NonEmptyList.one((Item.Image.Bin(1), Item.Image.Path("ore.png"))),
      Item.Bankable.Yes(stacks = true), stackable = false, noteable = true, equipmentType = None, InfoboxKey(1, List.empty)
    )
  private val cache = Cache(Set(ore), Set.empty, Set.empty, Set.empty, Set.empty)

  "RowSummary" - {
    "of" - {
      def test(effect: Effect, expected: String): Assertion =
        RowSummary.of(effect, cache.items, title = "the title") shouldBe expected

      "gives how many items an effect moves, adds, or removes" in {
        def bank(quantity: ItemQuantity) = Effect.MoveItem(ore.id, quantity, Kind.Inventory, notedInSource = false, Kind.Bank, noteInTarget = false)
        def add(change: ItemChange) = Effect.AddItem(ore.id, change, Kind.Inventory, note = false)

        test(bank(ItemQuantity.Max), "Bank all Iron ore")
        test(bank(ItemQuantity.Exact(1200)), "Bank 1,200 × Iron ore")
        test(add(ItemChange.By(5)), "Add 5 × Iron ore")
        test(add(ItemChange.By(-1)), "Remove Iron ore")
        test(add(ItemChange.Empty), "Remove all Iron ore")
      }

      "gives how many items a purchase buys" in {
        def buy(quantity: Int) = Effect.BuyFromShop(Shop.ID(1), ore.id, quantity, perRefresh = None, arrivalStock = None)

        test(buy(1200), "Buy 1,200 × Iron ore")
        test(buy(1), "Buy Iron ore")
      }

      "gives how much xp an effect gains, or its target" in {
        test(Effect.GainExp(Skill.Cooking, 10, Exp(25)), "Gain 250 Cooking xp")
        test(Effect.GainExpToTarget(Skill.Cooking, ExpTarget.AtLevel(Level(40)), None), "Gain Cooking xp to level 40")
      }

      "is the title for an effect with no amount" in
        test(Effect.SetBankPin, "the title")
    }

    "subject" - {
      "names the skill and level, or the item, of a single requirement" in {
        RowSummary.subject(Requirement.SkillLevel(Skill.Cooking, Level(40)), cache.items) shouldBe Some("Cooking level 40")
        RowSummary.subject(Requirement.Holds(ore.id, Requirement.Where.Inventory), cache.items) shouldBe Some("Iron ore")
      }

      "is nothing for a combined requirement" in {
        val level = Requirement.SkillLevel(Skill.Cooking, Level(40))
        RowSummary.subject(Requirement.And(level, level), cache.items) shouldBe None
      }
    }
  }
}
