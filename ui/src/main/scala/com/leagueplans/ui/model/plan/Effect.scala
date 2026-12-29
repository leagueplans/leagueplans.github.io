package com.leagueplans.ui.model.plan

import com.leagueplans.codec.decoding.Decoder
import com.leagueplans.codec.encoding.Encoder
import com.leagueplans.common.model.{Item, Shop, Skill}
import com.leagueplans.ui.model.player.item.Depository
import com.leagueplans.ui.model.player.skill.Exp

// Saved plans refer to effects by their position in this list, so new effects go at the end

enum Effect {
  /** A number of actions, each giving the same exp before the multiplier. A gain of a set amount of
    * exp is a single action. */
  case GainExp(skill: Skill, actions: Int, expEach: Exp)

  /** Adds items, or takes them away */
  case AddItem(item: Item.ID, change: ItemChange, target: Depository.Kind, note: Boolean)
  case MoveItem(
    item: Item.ID,
    quantity: ItemQuantity,
    source: Depository.Kind,
    notedInSource: Boolean,
    target: Depository.Kind,
    noteInTarget: Boolean
  )

  case UnlockSkill(skill: Skill)

  case CompleteQuest(quest: Int)
  case CompleteDiaryTask(task: Int)
  case CompleteLeagueTask(task: Int)
  case CompleteGridTile(tile: Int)

  /** Banks everything the inventory, or every equipment slot, holds when the effect applies, apart from
    * items that can't be banked */
  case DepositAll(source: Effect.DepositSource)

  /** Sets a bank PIN, which unlocks 20 more bank slots */
  case SetBankPin

  /** Buys a block of 50 bank slots from a banker. There are nine, bought in order and numbered
    * from 1, each for a set price in coins. The coins come from the inventory if it holds enough,
    * and otherwise from the bank, never from both. */
  case BuyBankSpace(block: Int)

  /** Gains exp in a skill until it reaches a target level or amount of exp. How much exp that takes
    * isn't stored. It's worked out from the skill's exp and multiplier each time the plan is
    * replayed, so it keeps up with changes earlier in the plan.
    *
    * With `expEach`, the gain is however many actions of that much base exp it takes, so the last
    * action can carry the skill past the target. Without it, the gain is the least that reaches the
    * target, which the multiplier can still carry a little past it. A skill already at the target
    * gains nothing. */
  case GainExpToTarget(skill: Skill, target: ExpTarget, expEach: Option[Exp])

  /** Buys an item from a shop, into the inventory, which also pays for it. The cost isn't stored. It's
    * worked out from the shop and the game mode each time the plan is replayed, so it keeps up with
    * both.
    *
    * @param quantity how many of the item, however many each purchase gives
    * @param perRefresh how many to buy each time the shop is full, or None for as many as it holds
    * @param arrivalStock the stock when the player gets to the shop, or None if it's full
    */
  case BuyFromShop(shop: Shop.ID, item: Item.ID, quantity: Int, perRefresh: Option[Int], arrivalStock: Option[Int])
}

object Effect {
  enum DepositSource {
    case Inventory, Equipment

    /** The places a deposit banks from */
    def places: List[Depository.Kind] =
      this match {
        case Inventory => List(Depository.Kind.Inventory)
        case Equipment => Depository.Kind.EquipmentSlot.values.toList
      }
  }

  object DepositSource {
    given Encoder[DepositSource] = Encoder.derived
    given Decoder[DepositSource] = Decoder.derived
  }

  extension (gain: GainExp) {
    /** The exp before the multiplier, up to the most a skill can have */
    def baseExp: Exp =
      Exp.tenths((gain.expEach.raw.toLong * gain.actions).min(Exp.max.raw).toInt)
  }

  given Encoder[Effect] = Encoder.derived
  given Decoder[Effect] = Decoder.derived
}
