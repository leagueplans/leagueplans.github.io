package com.leagueplans.ui.model.plan

import com.leagueplans.common.model.{Item, Shop, Skill}
import com.leagueplans.ui.model.plan.Effect.{AddItem, BuyFromShop, DepositAll, DepositSource, MoveItem}
import com.leagueplans.ui.model.plan.StopCondition.{Comparison, ItemCount, ItemForms, ItemLocation}
import com.leagueplans.ui.model.player.item.Depository.Kind
import com.leagueplans.ui.model.player.skill.Level
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class ItemsUsedTest extends AnyFreeSpec with Matchers {
  private val (first, second, third) = (Item.ID(1), Item.ID(2), Item.ID(3))

  private def holds(item: Item.ID): Requirement = Requirement.Holds(item, Requirement.Where.Inventory)

  "ItemsUsed" - {
    "finds the item an effect adds or moves" in {
      ItemsUsed.by(AddItem(first, ItemChange.By(1), Kind.Inventory, note = false)) shouldEqual Set(first)
      ItemsUsed.by(
        MoveItem(first, ItemQuantity.Max, Kind.Inventory, notedInSource = false, Kind.Bank, noteInTarget = false)
      ) shouldEqual Set(first)
      ItemsUsed.by(BuyFromShop(Shop.ID(1), first, 1, None, None)) shouldEqual Set(first)
      ItemsUsed.by(DepositAll(DepositSource.Inventory)) shouldEqual Set.empty
    }

    "finds every item in a requirement, however deep" in {
      val level = Requirement.SkillLevel(Skill.Agility, Level(2))
      ItemsUsed.by(Requirement.Or(holds(first), Requirement.And(level, Requirement.Or(holds(second), holds(third))))) shouldEqual Set(first, second, third)
      ItemsUsed.by(level) shouldEqual Set.empty
    }

    "replace" - {
      val swap = (item: Item.ID) => if (item == first) second else item

      def replaced(effects: List[Effect], requirements: List[Requirement], repetitions: Repetitions): Step =
        ItemsUsed.replace(
          Step("step").deepCopy(directEffects = EffectList(effects), requirements = requirements, repetitions = repetitions)
        )(swap)

      "swaps the item in effects" in {
        def effects(item: Item.ID): List[Effect] = List(
          AddItem(item, ItemChange.By(3), Kind.Bank, note = true),
          MoveItem(item, ItemQuantity.Max, Kind.Inventory, notedInSource = true, Kind.Bank, noteInTarget = false),
          BuyFromShop(Shop.ID(1), item, 5, Some(2), Some(3)),
          AddItem(third, ItemChange.Fill, Kind.Inventory, note = false)
        )
        replaced(effects(first), List.empty, Repetitions.once).directEffects.underlying shouldEqual effects(second)
      }

      "swaps the item in requirements, however deep" in {
        val level = Requirement.SkillLevel(Skill.Agility, Level(2))
        def requirement(item: Item.ID): Requirement =
          Requirement.Or(Requirement.And(level, Requirement.Holds(item, Requirement.Where.Equipped)), holds(third))
        replaced(List.empty, List(holds(first), requirement(first)), Repetitions.once).requirements shouldEqual
          List(holds(second), requirement(second))
      }

      "swaps the item in repeat conditions, however deep" in {
        def until(item: Item.ID): Repetitions =
          Repetitions.Until(
            StopCondition.Or(
              StopCondition.FreeInventorySlots(Comparison.AtMost, 0, stopBefore = false),
              StopCondition.And(
                ItemCount(item, ItemLocation.Bank, ItemForms.Noted, Comparison.AtLeast, 5, stopBefore = true),
                ItemCount(third, ItemLocation.Worn, ItemForms.Unnoted, Comparison.AtMost, 1, stopBefore = false)
              )
            ),
            max = Some(7)
          )
        replaced(List.empty, List.empty, until(first)).repetitions shouldEqual until(second)
      }

      "leaves everything else alone" in {
        val step = Step("step").deepCopy(
          directEffects = EffectList(List(DepositAll(DepositSource.Inventory), Effect.SetBankPin, Effect.CompleteQuest(1))),
          requirements = List(Requirement.SkillLevel(Skill.Agility, Level(2))),
          repetitions = Repetitions.Fixed(4),
          duration = Duration.ticks(9),
          location = Some(WorldPoint(1, 2, 0))
        )
        ItemsUsed.replace(step)(swap) shouldEqual step
      }
    }
  }
}
