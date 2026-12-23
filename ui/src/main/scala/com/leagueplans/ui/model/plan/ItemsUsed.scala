package com.leagueplans.ui.model.plan

import com.leagueplans.common.model.Item

/** The items that effects and requirements refer to. Every case is listed, so that the compiler points
  * here when one is added. */
object ItemsUsed {
  def by(effect: Effect): Set[Item.ID] =
    effect match {
      case Effect.AddItem(item, _, _, _) => Set(item)
      case Effect.MoveItem(item, _, _, _, _, _) => Set(item)
      case _: (Effect.GainExp | Effect.GainExpToTarget | Effect.UnlockSkill | Effect.CompleteQuest |
        Effect.CompleteDiaryTask | Effect.CompleteLeagueTask | Effect.CompleteGridTile | Effect.DepositAll |
        Effect.BuyBankSpace) | Effect.SetBankPin => Set.empty
    }

  def by(requirement: Requirement): Set[Item.ID] =
    requirement match {
      case Requirement.Holds(item, _) => Set(item)
      case Requirement.And(left, right) => by(left) ++ by(right)
      case Requirement.Or(left, right) => by(left) ++ by(right)
      case _: Requirement.SkillLevel => Set.empty
    }
}
