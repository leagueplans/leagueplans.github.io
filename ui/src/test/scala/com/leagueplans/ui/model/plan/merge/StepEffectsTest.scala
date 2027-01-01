package com.leagueplans.ui.model.plan.merge

import cats.data.NonEmptyList
import com.leagueplans.common.model.{EquipmentType, InfoboxKey, Item, Skill}
import com.leagueplans.ui.model.plan.{Effect, EffectList, ExpTarget, ItemChange, ItemQuantity}
import com.leagueplans.ui.model.plan.Effect.{AddItem, DepositAll, DepositSource, MoveItem}
import com.leagueplans.ui.model.plan.ItemQuantity.{Exact, Max}
import com.leagueplans.ui.model.player.item.{BankSpace, Depository}
import com.leagueplans.ui.model.player.item.Depository.Kind
import com.leagueplans.ui.model.player.item.Depository.Kind.EquipmentSlot
import com.leagueplans.ui.model.player.league.LeagueStatus
import com.leagueplans.ui.model.player.skill.{Exp, Level, Stats}
import com.leagueplans.ui.model.player.{GridStatus, Player}
import com.leagueplans.ui.model.player.item.ItemRules
import com.leagueplans.ui.model.player.shop.TestShops
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class StepEffectsTest extends AnyFreeSpec with Matchers {
  private val logs = Item.ID(1)
  private val lobster = Item.ID(2)
  private val arrows = Item.ID(3)
  private val sword = Item.ID(4)
  private val dagger = Item.ID(5)
  private val shield = Item.ID(6)
  private val greatsword = Item.ID(7)
  private val bolts = Item.ID(8)
  /** Worn as a weapon, and can't be banked */
  private val relic = Item.ID(9)

  private val wornAs: Map[Item.ID, EquipmentType] = Map(
    sword -> EquipmentType.Weapon,
    dagger -> EquipmentType.Weapon,
    shield -> EquipmentType.Shield,
    greatsword -> EquipmentType.TwoHanded,
    relic -> EquipmentType.Weapon,
    bolts -> EquipmentType.Ammo
  )

  private val items: Map[Item.ID, Item] =
    (List(logs -> false, lobster -> false, arrows -> true, BankSpace.coins -> true) ++ wornAs.keys.map(id => id -> (id == bolts))).map((id, stackable) =>
      id -> Item(
        id,
        gameID = None,
        s"Item $id",
        examine = "",
        NonEmptyList.one((Item.Image.Bin(1), Item.Image.Path("1/1.png"))),
        if (id == relic) Item.Bankable.No else Item.Bankable.Yes(stacks = true),
        stackable,
        noteable = !stackable,
        equipmentType = wornAs.get(id),
        infobox = InfoboxKey(1, List.empty)
      )
    ).toMap

  private val rules = ItemRules((TestShops.items.map(item => item.id -> item).toMap ++ items), TestShops.purchases)

  private def move(item: Item.ID, quantity: ItemQuantity, source: Depository.Kind, target: Depository.Kind): MoveItem =
    MoveItem(item, quantity, source, notedInSource = false, target, noteInTarget = false)

  private def withdraw(quantity: ItemQuantity, item: Item.ID = logs): MoveItem = move(item, quantity, Kind.Bank, Kind.Inventory)
  private def bank(quantity: ItemQuantity, item: Item.ID = logs): MoveItem = move(item, quantity, Kind.Inventory, Kind.Bank)
  private def add(change: ItemChange, item: Item.ID = logs): AddItem = AddItem(item, change, Kind.Inventory, note = false)

  private def player(contents: ((Depository.Kind, Item.ID), Int)*): Player =
    Player(
      Stats(),
      contents
        .groupBy { case ((kind, _), _) => kind }
        .map((kind, entries) => kind -> Depository(entries.map { case ((_, item), n) => (item, false) -> n }.toMap, kind)),
      Set.empty,
      Set.empty,
      LeagueStatus(0, Set.empty, Set.empty),
      GridStatus(Set.empty)
    )

  private def merged(effects: Effect*): List[Effect] =
    effects.foldLeft(EffectList.empty)(StepEffects.add(_, _, playerAtStart = None, rules)).underlying

  "StepEffects" - {
    "adds up exact amounts of the same move" in {
      merged(withdraw(Exact(2)), withdraw(Exact(3))) shouldBe List(withdraw(Exact(5)))
    }

    "cancels out exact moves the opposite way" in {
      merged(withdraw(Exact(5)), bank(Exact(2))) shouldBe List(withdraw(Exact(3)))
      merged(withdraw(Exact(2)), bank(Exact(2))) shouldBe List.empty
    }

    "adds up exact additions and removals, which cancel out at nothing" in {
      merged(add(ItemChange.By(2)), add(ItemChange.By(3))) shouldBe List(add(ItemChange.By(5)))
      merged(add(ItemChange.By(5)), add(ItemChange.By(-2))) shouldBe List(add(ItemChange.By(3)))
      merged(add(ItemChange.By(5)), add(ItemChange.By(-5))) shouldBe List.empty
    }

    "keeps noted and unnoted items apart" in {
      val addNoted = AddItem(logs, ItemChange.By(3), Kind.Inventory, note = true)
      merged(add(ItemChange.By(2)), addNoted) shouldBe List(add(ItemChange.By(2)), addNoted)
    }

    "lets a move of everything take the place of earlier moves between the same places, either way" in {
      merged(withdraw(Exact(2)), withdraw(Max)) shouldBe List(withdraw(Max))
      merged(withdraw(Exact(5)), bank(Max)) shouldBe List(bank(Max))
      val equip = move(arrows, Max, Kind.Bank, EquipmentSlot.Ammo)
      val unequip = move(arrows, Max, EquipmentSlot.Ammo, Kind.Bank)
      merged(equip, unequip, equip, unequip, equip) shouldBe List(equip)
    }

    "lets emptying a place take the place of earlier changes to it" in {
      merged(add(ItemChange.By(3)), add(ItemChange.Fill), add(ItemChange.Empty)) shouldBe List(add(ItemChange.Empty))
    }

    "lets a deposit take the place of earlier moves between the place and the bank" in {
      val equip = move(arrows, Exact(10), Kind.Bank, EquipmentSlot.Ammo)
      merged(withdraw(Exact(5)), equip, DepositAll(DepositSource.Inventory)) shouldBe
        List(equip, DepositAll(DepositSource.Inventory))
      merged(DepositAll(DepositSource.Inventory), Effect.CompleteQuest(1), DepositAll(DepositSource.Inventory)) shouldBe
        List(DepositAll(DepositSource.Inventory), Effect.CompleteQuest(1))
    }

    "lets a deposit take the place of equipping from the bank, unless that took off something that can't be banked" in {
      val equip = move(sword, Exact(1), Kind.Bank, EquipmentSlot.Weapon)
      val effects = List(equip, DepositAll(DepositSource.Equipment))
      def mergedFrom(worn: Item.ID) =
        StepEffects.reconcile(EffectList(effects), Some(player((Kind.Bank, sword) -> 1, (EquipmentSlot.Weapon, worn) -> 1)), rules).underlying
      mergedFrom(dagger) shouldBe List(DepositAll(DepositSource.Equipment))
      mergedFrom(relic) shouldBe effects
      merged(effects*) shouldBe effects
    }

    "lets filling a place take the place of earlier changes to it, for items that take a slot each" in {
      merged(add(ItemChange.By(-2)), add(ItemChange.Fill)) shouldBe List(add(ItemChange.Fill))
      merged(add(ItemChange.Empty), add(ItemChange.Fill)) shouldBe List(add(ItemChange.Fill))
      // Filling with a stackable item adds nothing, so the removal still stands
      merged(add(ItemChange.By(-2), arrows), add(ItemChange.Fill, arrows)) shouldBe
        List(add(ItemChange.By(-2), arrows), add(ItemChange.Fill, arrows))
    }

    "keeps the later choice between an exact amount and the most" in {
      merged(withdraw(Max), withdraw(Exact(2))) shouldBe List(withdraw(Exact(2)))
      merged(add(ItemChange.By(2)), add(ItemChange.Fill)) shouldBe List(add(ItemChange.Fill))
      merged(add(ItemChange.Fill), add(ItemChange.By(2))) shouldBe List(add(ItemChange.By(2)))
      merged(add(ItemChange.Empty), add(ItemChange.By(-4))) shouldBe List(add(ItemChange.By(-4)))
    }

    "keeps an addition after emptying a place, which leaves only what's added" in {
      merged(add(ItemChange.Empty), add(ItemChange.By(4))) shouldBe List(add(ItemChange.Empty), add(ItemChange.By(4)))
    }

    "puts what stands in for an earlier effect where that was, if what came between needs the space it frees" in {
      val addLobsters = add(ItemChange.By(3), lobster)
      merged(bank(Exact(3)), addLobsters, bank(Max)) shouldBe List(bank(Max), addLobsters)
    }

    "doesn't merge past an effect the later one depends on" - {
      "equipping again after unequipping everything" in {
        val equip = move(arrows, Exact(10), Kind.Bank, EquipmentSlot.Ammo)
        val unequip = move(arrows, Max, EquipmentSlot.Ammo, Kind.Bank)
        merged(equip, unequip, equip) shouldBe List(unequip, equip)
      }

      "withdrawing after depositing everything" in {
        merged(DepositAll(DepositSource.Inventory), withdraw(Exact(5)), DepositAll(DepositSource.Inventory)) shouldBe
          List(DepositAll(DepositSource.Inventory))
        merged(withdraw(Exact(5)), DepositAll(DepositSource.Inventory), withdraw(Exact(3))) shouldBe
          List(DepositAll(DepositSource.Inventory), withdraw(Exact(3)))
      }

      "a fill, which depends on the inventory's space" in {
        merged(withdraw(Exact(5)), withdraw(Max, lobster), withdraw(Exact(3))) shouldBe
          List(withdraw(Exact(5)), withdraw(Max, lobster), withdraw(Exact(3)))
      }

      "a move that supplies what the later one takes" in {
        // Banking 10 equipped arrows relies on the equip before it
        val equip = move(arrows, Max, Kind.Inventory, EquipmentSlot.Ammo)
        val bankSome = move(arrows, Exact(10), EquipmentSlot.Ammo, Kind.Bank)
        val unequip = move(arrows, Max, EquipmentSlot.Ammo, Kind.Inventory)
        merged(equip, bankSome, unequip) shouldBe List(equip, bankSome, unequip)
      }

      "buying bank space, which takes coins from the inventory or the bank, and may free a slot" in {
        val coins = BankSpace.coins
        merged(withdraw(Exact(5), coins), Effect.BuyBankSpace(1), withdraw(Exact(3), coins)) shouldBe
          List(withdraw(Exact(5), coins), Effect.BuyBankSpace(1), withdraw(Exact(3), coins))
        merged(withdraw(Exact(2)), Effect.BuyBankSpace(1), withdraw(Exact(3))) shouldBe
          List(withdraw(Exact(2)), Effect.BuyBankSpace(1), withdraw(Exact(3)))
      }

      "a removal that frees the space the later one takes" in {
        merged(withdraw(Exact(2)), add(ItemChange.By(-3), lobster), withdraw(Exact(3))) shouldBe
          List(withdraw(Exact(2)), add(ItemChange.By(-3), lobster), withdraw(Exact(3)))
      }
    }

    "keeps one equip of an unstackable item equipped twice, as the second swaps it for itself" in {
      val equip = move(sword, Exact(1), Kind.Inventory, EquipmentSlot.Weapon)
      merged(equip, equip) shouldBe List(equip)
    }

    "adds up a stackable item equipped twice" in {
      val equip = move(bolts, Exact(1), Kind.Inventory, EquipmentSlot.Ammo)
      merged(equip, equip) shouldBe List(move(bolts, Exact(2), Kind.Inventory, EquipmentSlot.Ammo))
    }

    "merges equipping and unequipping into what equipping took off" - {
      val equip = move(sword, Exact(1), Kind.Inventory, EquipmentSlot.Weapon)
      val unequip = move(sword, Exact(1), EquipmentSlot.Weapon, Kind.Inventory)
      def added(start: Player, effects: Effect*) =
        effects.foldLeft(EffectList.empty)(StepEffects.add(_, _, Some(start), rules)).underlying

      "which is nothing when nothing was in the way" in {
        added(player((Kind.Inventory, sword) -> 1), equip, unequip) shouldBe empty
      }

      "or the item that was" in {
        added(player((Kind.Inventory, sword) -> 1, (EquipmentSlot.Weapon, dagger) -> 1), equip, unequip) shouldBe
          List(move(dagger, Exact(1), EquipmentSlot.Weapon, Kind.Inventory))
      }

      "or both a weapon and a shield, for a two-handed weapon" in {
        val start = player((Kind.Bank, greatsword) -> 1, (EquipmentSlot.Weapon, dagger) -> 1, (EquipmentSlot.Shield, shield) -> 1)
        added(start, move(greatsword, Exact(1), Kind.Bank, EquipmentSlot.Weapon), move(greatsword, Exact(1), EquipmentSlot.Weapon, Kind.Bank)) shouldBe
          List(move(dagger, Exact(1), EquipmentSlot.Weapon, Kind.Bank), move(shield, Exact(1), EquipmentSlot.Shield, Kind.Bank))
      }

      "and cancels unequipping and equipping again" in {
        added(player((EquipmentSlot.Weapon, sword) -> 1), unequip, equip) shouldBe empty
      }

      "but keeps them apart without the player, which says what was in the way" in {
        merged(equip, unequip) shouldBe List(equip, unequip)
        merged(unequip, equip) shouldBe List(unequip, equip)
      }
    }

    "merges withdrawals past equipping from the bank, which only puts back what can be worn" in {
      val equip = move(sword, Exact(1), Kind.Bank, EquipmentSlot.Weapon)
      merged(withdraw(Exact(5)), equip, withdraw(Exact(3))) shouldBe List(withdraw(Exact(8)), equip)
      val withdrawDagger = move(dagger, Exact(1), Kind.Bank, Kind.Inventory)
      merged(withdrawDagger, equip, withdrawDagger) shouldBe List(withdrawDagger, equip, withdrawDagger)
    }

    "keeps different directions apart, as in banking all but two" in {
      merged(bank(Max), withdraw(Exact(2))) shouldBe List(bank(Max), withdraw(Exact(2)))
      merged(add(ItemChange.Fill), add(ItemChange.By(-2))) shouldBe List(add(ItemChange.Fill), add(ItemChange.By(-2)))
    }

    "when reconciled, merges effects that can now meet, without keeping later choices" in {
      val removeLobsters = add(ItemChange.By(-3), lobster)
      StepEffects.reconcile(EffectList(List(withdraw(Exact(2)), withdraw(Exact(3)))), playerAtStart = None, rules).underlying shouldBe List(withdraw(Exact(5)))
      // Deleting what separated a fill from an exact addition doesn't replace the fill
      StepEffects.reconcile(EffectList(List(add(ItemChange.Fill), add(ItemChange.By(2)))), playerAtStart = None, rules).underlying shouldBe
        List(add(ItemChange.Fill), add(ItemChange.By(2)))
      StepEffects.reconcile(EffectList(List(withdraw(Max), withdraw(Exact(2)))), playerAtStart = None, rules).underlying shouldBe
        List(withdraw(Max), withdraw(Exact(2)))
      StepEffects.reconcile(EffectList(List(withdraw(Exact(2)), removeLobsters, withdraw(Exact(3)))), playerAtStart = None, rules).underlying shouldBe
        List(withdraw(Exact(2)), removeLobsters, withdraw(Exact(3)))
    }

    "merges past effects that don't touch what the later one does" in {
      merged(withdraw(Exact(2)), withdraw(Exact(4), lobster), Effect.CompleteQuest(1), withdraw(Exact(3))) shouldBe
        List(withdraw(Exact(5)), withdraw(Exact(4), lobster), Effect.CompleteQuest(1))
      merged(withdraw(Exact(2)), Effect.SetBankPin, withdraw(Exact(3))) shouldBe List(withdraw(Exact(5)), Effect.SetBankPin)
    }
    "keeps effects apart when what they add up to is more than an effect can hold" - {
      val huge = 1500000000

      "for items added or removed" in {
        merged(add(ItemChange.By(huge)), add(ItemChange.By(huge))) shouldBe List(add(ItemChange.By(huge)), add(ItemChange.By(huge)))
        merged(add(ItemChange.By(-huge)), add(ItemChange.By(-huge))) shouldBe List(add(ItemChange.By(-huge)), add(ItemChange.By(-huge)))
        merged(add(ItemChange.By(huge)), add(ItemChange.By(-huge))) shouldBe empty
      }

      "for items moved" in {
        merged(withdraw(Exact(huge)), withdraw(Exact(huge))) shouldBe List(withdraw(Exact(huge)), withdraw(Exact(huge)))
      }

      "for exp" in {
        def gain(actions: Int, each: Int) = Effect.GainExp(Skill.Attack, actions, Exp(each))
        merged(gain(1, 150000000), gain(1, 150000000)) shouldBe List(gain(1, 150000000), gain(1, 150000000))
        merged(gain(1, 100000000), gain(1, 100000000)) shouldBe List(gain(2, 100000000))
      }
    }

    "merging exp" - {
      def gain(skill: Skill, actions: Int, each: Int): Effect = Effect.GainExp(skill, actions, Exp(each))

      "adds the actions of exp effects with the same exp each" in {
        merged(gain(Skill.Attack, 2, 35), gain(Skill.Attack, 3, 35)) shouldBe List(gain(Skill.Attack, 5, 35))
        merged(gain(Skill.Attack, 1, 10), gain(Skill.Attack, 1, 10)) shouldBe List(gain(Skill.Attack, 2, 10))
      }

      "keeps exp effects with different exp each apart" in {
        merged(gain(Skill.Attack, 2, 35), gain(Skill.Attack, 2, 20)) shouldBe List(gain(Skill.Attack, 2, 35), gain(Skill.Attack, 2, 20))
        merged(gain(Skill.Attack, 1, 10), gain(Skill.Attack, 1, 5)) shouldBe List(gain(Skill.Attack, 1, 10), gain(Skill.Attack, 1, 5))
      }

      "merges past exp for other skills" in {
        merged(gain(Skill.Attack, 1, 10), gain(Skill.Magic, 1, 3), gain(Skill.Attack, 1, 10)) shouldBe
          List(gain(Skill.Attack, 2, 10), gain(Skill.Magic, 1, 3))
      }

      "doesn't merge past a gain until a target for the same skill, which works out from its exp" in {
        val gain = Effect.GainExp(Skill.Attack, 1, Exp(10))
        val toTarget = Effect.GainExpToTarget(Skill.Attack, ExpTarget.AtLevel(Level(10)), None)
        merged(gain, toTarget, gain) shouldBe List(gain, toTarget, gain)
        merged(gain, Effect.GainExpToTarget(Skill.Magic, ExpTarget.AtLevel(Level(10)), None), gain) shouldBe
          List(Effect.GainExp(Skill.Attack, 2, Exp(10)), Effect.GainExpToTarget(Skill.Magic, ExpTarget.AtLevel(Level(10)), None))
      }

      "doesn't merge past what can raise the multiplier" in {
        val gain = Effect.GainExp(Skill.Attack, 1, Exp(10))
        merged(gain, Effect.CompleteLeagueTask(1), gain) shouldBe List(gain, Effect.CompleteLeagueTask(1), gain)
        merged(gain, Effect.CompleteGridTile(1), gain) shouldBe List(gain, Effect.CompleteGridTile(1), gain)
      }
    }

    "keeps a gain until a target that the skill has already reached, as an earlier step could change" in {
      val start = player().copy(stats = Stats(Skill.Attack -> Exp(1000)))
      val toTarget = Effect.GainExpToTarget(Skill.Attack, ExpTarget.AtLevel(Level(5)), None)
      StepEffects.add(EffectList.empty, toTarget, Some(start), rules).underlying shouldBe List(toTarget)
      StepEffects.reconcile(EffectList(List(toTarget)), Some(start), rules).underlying shouldBe List(toTarget)
    }

    "drops what a merge leaves that comes to nothing at the step" - {
      val equip = move(arrows, Max, Kind.Bank, EquipmentSlot.Ammo)
      val unequip = move(arrows, Max, EquipmentSlot.Ammo, Kind.Bank)
      def added(start: Player, effects: Effect*) =
        effects.foldLeft(EffectList.empty)(StepEffects.add(_, _, Some(start), rules)).underlying

      "when an effect is added" in {
        // Nothing was equipped, so unequipping everything equipped does nothing
        added(player((Kind.Bank, arrows) -> 100), equip, unequip) shouldBe empty
        // Something was, so it still unequips that
        added(player((Kind.Bank, arrows) -> 100, (EquipmentSlot.Ammo, arrows) -> 5), equip, unequip) shouldBe List(unequip)
      }

      "whichever kind of effect it is" in {
        added(player(), add(ItemChange.By(3)), add(ItemChange.Empty)) shouldBe empty
        added(player((Kind.Bank, logs) -> 5), withdraw(Exact(5)), DepositAll(DepositSource.Inventory)) shouldBe empty
      }

      "but keeps what comes to something only because of an earlier effect" in {
        added(player(), add(ItemChange.By(5)), bank(Exact(2)), bank(Max)) shouldBe List(add(ItemChange.By(5)), bank(Max))
      }

      "but keeps an effect that comes to nothing when it's added on its own, even if it's repeated" in {
        added(player(), unequip) shouldBe List(unequip)
        val deposit = DepositAll(DepositSource.Inventory)
        added(player(), deposit, deposit) shouldBe List(deposit)
      }

      "when reconciled, but not what was already there, nor without the player at the start" in {
        val start = player((Kind.Bank, arrows) -> 100)
        // As after deleting what separated the equip from the unequip
        StepEffects.reconcile(EffectList(List(equip, unequip)), Some(start), rules).underlying shouldBe empty
        StepEffects.reconcile(EffectList(List(unequip)), Some(start), rules).underlying shouldBe List(unequip)
        StepEffects.reconcile(EffectList(List(equip, unequip)), None, rules).underlying shouldBe List(unequip)
      }
    }

    "purchases" - {
      import TestShops.{basket, buy, coins, feather, gone, knife, rope}

      "add up when they're of the same thing, bought the same way" in {
        merged(buy(knife, 5), buy(knife, 7)) shouldBe List(buy(knife, 12))
        // Even when they're identical, which is dropped for some effects
        merged(buy(knife, 5), buy(knife, 5)) shouldBe List(buy(knife, 10))
      }

      "add up when reconciled" in {
        StepEffects.reconcile(EffectList(List(buy(knife, 5), buy(knife, 5))), playerAtStart = None, rules).underlying shouldBe
          List(buy(knife, 10))
      }

      "stay apart when they're bought another way, elsewhere, or come to more than an effect holds" in {
        def staysApart(effects: Effect*) = merged(effects*) shouldBe effects.toList
        staysApart(buy(knife, 5), buy(knife, 5).copy(perRefresh = Some(2)))
        staysApart(buy(knife, 5), buy(knife, 5).copy(arrivalStock = Some(2)))
        staysApart(buy(knife, 5), buy(knife, 5).copy(shop = gone))
        staysApart(buy(knife, 5), buy(rope, 5))
        staysApart(buy(feather, Int.MaxValue), buy(feather, 100))
      }

      "don't move before what supplies their currency or their space" in {
        val getCoins = add(ItemChange.By(100), coins.id)
        merged(buy(knife, 5), getCoins, buy(knife, 5)) shouldBe List(buy(knife, 5), getCoins, buy(knife, 5))
        val makeSpace = add(ItemChange.By(-2), lobster)
        merged(buy(knife, 5), makeSpace, buy(knife, 5)) shouldBe List(buy(knife, 5), makeSpace, buy(knife, 5))
        // Another purchase could have spent the last of the coins, freeing the slot they were in
        merged(buy(knife, 5), buy(rope, 1), buy(knife, 5)) shouldBe List(buy(knife, 5), buy(rope, 1), buy(knife, 5))
      }

      "stay where they are between removals of notes that they could be paid with" in {
        val drop = AddItem(TestShops.logs.id, ItemChange.By(-5), Kind.Inventory, note = true)
        val forLogs = rules.copy(purchases = TestShops.purchasesForLogs)
        val effects = List(drop, buy(knife, 1), drop)
        effects.foldLeft(EffectList.empty)(StepEffects.add(_, _, playerAtStart = None, forLogs)).underlying shouldBe effects
        // Coins can't be noted, so it doesn't matter when they're dropped
        val dropCoins = add(ItemChange.By(-5), coins.id)
        merged(dropCoins, buy(knife, 1), dropCoins) shouldBe List(add(ItemChange.By(-10), coins.id), buy(knife, 1))
      }

      "move past what has nothing to do with them" in {
        val gain = Effect.GainExp(Skill.Fishing, 1, Exp(10))
        merged(buy(basket, 1), gain, buy(basket, 1)) shouldBe List(buy(basket, 2), gain)
      }
    }
  }
}
