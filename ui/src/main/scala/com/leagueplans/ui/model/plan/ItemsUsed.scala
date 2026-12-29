package com.leagueplans.ui.model.plan

import com.leagueplans.common.model.Item

/** The items that the parts of a step refer to. Every case is listed, so that the compiler points here
  * when one is added. */
object ItemsUsed {
  def by(effect: Effect): Set[Item.ID] =
    effect match {
      case Effect.AddItem(item, _, _, _) => Set(item)
      case Effect.MoveItem(item, _, _, _, _, _) => Set(item)
      // What it costs isn't part of the effect
      case buy: Effect.BuyFromShop => Set(buy.item)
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
  /** The step with each item swapped for the one that `f` gives */
  def replace(step: Step)(f: Item.ID => Item.ID): Step =
    step.deepCopy(
      directEffects = EffectList(step.directEffects.underlying.map(replace(_)(f))),
      requirements = step.requirements.map(replace(_)(f)),
      repetitions = replace(step.repetitions)(f)
    )

  def replace(effect: Effect)(f: Item.ID => Item.ID): Effect =
    effect match {
      case add: Effect.AddItem => add.copy(item = f(add.item))
      case move: Effect.MoveItem => move.copy(item = f(move.item))
      case buy: Effect.BuyFromShop => buy.copy(item = f(buy.item))
      case _: (Effect.GainExp | Effect.GainExpToTarget | Effect.UnlockSkill | Effect.CompleteQuest |
        Effect.CompleteDiaryTask | Effect.CompleteLeagueTask | Effect.CompleteGridTile | Effect.DepositAll |
        Effect.BuyBankSpace) | Effect.SetBankPin => effect
    }

  def replace(requirement: Requirement)(f: Item.ID => Item.ID): Requirement =
    requirement match {
      case holds: Requirement.Holds => holds.copy(item = f(holds.item))
      case Requirement.And(left, right) => Requirement.And(replace(left)(f), replace(right)(f))
      case Requirement.Or(left, right) => Requirement.Or(replace(left)(f), replace(right)(f))
      case _: Requirement.SkillLevel => requirement
    }

  private def replace(repetitions: Repetitions)(f: Item.ID => Item.ID): Repetitions =
    repetitions match {
      case Repetitions.Until(condition, max) => Repetitions.Until(replace(condition)(f), max)
      case _: Repetitions.Fixed => repetitions
    }

  private def replace(condition: StopCondition)(f: Item.ID => Item.ID): StopCondition =
    condition match {
      case count: StopCondition.ItemCount => count.copy(item = f(count.item))
      case StopCondition.And(left, right) => StopCondition.And(replace(left)(f), replace(right)(f))
      case StopCondition.Or(left, right) => StopCondition.Or(replace(left)(f), replace(right)(f))
      case _: (StopCondition.SkillReaches | StopCondition.FreeInventorySlots | StopCondition.TimeElapsed) => condition
    }
}
