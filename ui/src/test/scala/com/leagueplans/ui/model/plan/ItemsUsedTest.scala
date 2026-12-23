package com.leagueplans.ui.model.plan

import com.leagueplans.common.model.{Item, Skill}
import com.leagueplans.ui.model.plan.Effect.{AddItem, DepositAll, DepositSource, MoveItem}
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
      ItemsUsed.by(DepositAll(DepositSource.Inventory)) shouldEqual Set.empty
    }

    "finds every item in a requirement, however deep" in {
      val level = Requirement.SkillLevel(Skill.Agility, Level(2))
      ItemsUsed.by(Requirement.Or(holds(first), Requirement.And(level, Requirement.Or(holds(second), holds(third))))) shouldEqual Set(first, second, third)
      ItemsUsed.by(level) shouldEqual Set.empty
    }
  }
}
