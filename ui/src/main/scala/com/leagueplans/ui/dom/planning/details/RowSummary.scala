package com.leagueplans.ui.dom.planning.details

import com.leagueplans.common.model.Item
import com.leagueplans.ui.model.plan.{Effect, ExpTarget, ItemChange, ItemQuantity, Requirement}
import com.leagueplans.ui.model.player.item.{Depository, ItemActions}

/** A row of the step details in a few words, such as for the message about deleting it */
object RowSummary {
  /** An effect in a line of text, with its amount, such as "Bank all Iron ore"
    *
    * @param title the title of its row, for an effect with no amount
    */
  def of(effect: Effect, items: Item.ID => Item, title: => String): String =
    effect match {
      case gain: Effect.GainExp => s"Gain ${gain.baseExp} ${gain.skill} xp"
      case Effect.GainExpToTarget(skill, ExpTarget.AtLevel(level), _) => s"Gain $skill xp to level $level"
      case Effect.GainExpToTarget(skill, ExpTarget.AtExp(exp), _) => s"Gain $skill xp to ${RowAmounts.formatXp(exp)}"
      case Effect.AddItem(item, ItemChange.By(n), _, _) =>
        s"${if (n < 0) "Remove" else "Add"} ${ItemActions.describe(items(item), ItemQuantity.Exact(n.abs))}"
      case Effect.AddItem(item, ItemChange.Empty, _, _) =>
        s"Remove ${ItemActions.describe(items(item), ItemQuantity.Max)}"
      case Effect.MoveItem(item, quantity, source, _, target, _) =>
        s"${moveVerb(source, target)} ${ItemActions.describe(items(item), quantity)}"
      case Effect.BuyFromShop(_, item, quantity, _, _) =>
        s"Buy ${ItemActions.describe(items(item), ItemQuantity.Exact(quantity))}"
      case _ => title
    }

  /** What a requirement is for in a line of text, if it's a single one */
  def subject(requirement: Requirement, items: Item.ID => Item): Option[String] =
    requirement match {
      case Requirement.SkillLevel(skill, level) => Some(s"$skill level $level")
      case Requirement.Holds(item, _) => Some(items(item).fullName)
      case _: (Requirement.And | Requirement.Or) => None
    }

  /** The button on an item's card that makes the move, or "Move" for routes no button takes */
  def moveVerb(source: Depository.Kind, target: Depository.Kind): String =
    (source, target) match {
      case (Depository.Kind.Bank, Depository.Kind.Inventory) => "Withdraw"
      case (_, Depository.Kind.Bank) => "Bank"
      case (_, _: Depository.Kind.EquipmentSlot) => "Equip"
      case (_: Depository.Kind.EquipmentSlot, Depository.Kind.Inventory) => "Unequip"
      case _ => "Move"
    }
}
