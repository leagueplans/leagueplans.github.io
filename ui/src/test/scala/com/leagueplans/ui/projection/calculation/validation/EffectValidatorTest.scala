package com.leagueplans.ui.projection.calculation.validation

import cats.data.NonEmptyList
import com.leagueplans.common.model.{EquipmentType, GridTile, InfoboxKey, Item, LeagueTask, LeagueTaskTier, Skill}
import com.leagueplans.ui.model.plan.Effect.*
import com.leagueplans.ui.model.plan.{Effect, ExpTarget, ItemChange, ItemQuantity, Plan}
import com.leagueplans.ui.model.player.diary.{DiaryRegion, DiaryTask, DiaryTier}
import com.leagueplans.ui.model.player.item.Depository
import com.leagueplans.ui.model.player.item.Depository.Kind
import com.leagueplans.ui.model.player.item.Depository.Kind.EquipmentSlot
import com.leagueplans.ui.model.player.league.LeagueStatus
import com.leagueplans.ui.model.player.mode.{GridMaster, LeaguesI, LeaguesII, MainGame, Mode}
import com.leagueplans.ui.model.player.skill.{Exp, Level, Stats}
import com.leagueplans.ui.model.player.{Cache, GridStatus, Player, Quest}
import com.leagueplans.ui.projection.calculation.EffectResolver
import com.leagueplans.ui.model.player.shop.Purchases
import com.leagueplans.ui.model.player.shop.TestShops
import org.scalatest.Assertion
import org.scalatest.freespec.AnyFreeSpec
import org.scalatest.matchers.should.Matchers

final class EffectValidatorTest extends AnyFreeSpec with Matchers {
  private def item(id: Int, name: String, bankable: Item.Bankable = Item.Bankable.Yes(stacks = true), noteable: Boolean = true, equipmentType: Option[EquipmentType] = None): Item =
    Item(
      Item.ID(id),
      gameID = None,
      name,
      examine = "",
      NonEmptyList.one((Item.Image.Bin(1), Item.Image.Path("1/1.png"))),
      bankable,
      stackable = false,
      noteable,
      equipmentType,
      infobox = InfoboxKey(id, List.empty)
    )

  private val logs = item(1, "Logs")
  private val present = item(2, "A big present", bankable = Item.Bankable.No)
  private val axe = item(3, "Rune axe", equipmentType = Some(EquipmentType.Weapon))
  private val shield = item(4, "Rune kiteshield", equipmentType = Some(EquipmentType.Shield))
  private val greatsword = item(5, "Rune 2h sword", equipmentType = Some(EquipmentType.TwoHanded))

  private val relic = item(6, "Relic", bankable = Item.Bankable.No, equipmentType = Some(EquipmentType.Weapon))

  private val stone = item(7, "Stone", noteable = false)

  private val cache = Cache(
    Set(stone, logs, present, axe, shield, greatsword, relic) ++ TestShops.items,
    Set(Quest(1, "Cook's Assistant", points = 1)),
    Set(DiaryTask(1, DiaryRegion.Ardougne, DiaryTier.Easy, "Pick a flower")),
    Set(LeagueTask(1, "Task", "Do a task", leagues1Props = Some(LeagueTaskTier.Easy))),
    Set(GridTile(1, "Fill a tile", row = 0, column = 0))
  )
  private val resolver = EffectResolver(List.empty, _ => 0, cache, TestShops.purchases)

  private def player(contents: ((Depository.Kind, Item), Int)*): Player =
    Player(
      Stats(),
      contents.groupMap(_._1._1) { case ((_, item), n) => (item.id, false) -> n }.map((kind, stacks) => kind -> Depository(stacks.toMap, kind)),
      Set.empty,
      Set.empty,
      LeagueStatus(0, Set.empty, Set(Skill.Fishing)),
      GridStatus(Set.empty)
    )

  private def problems(effect: Effect, player: Player, mode: Mode = MainGame): List[String] =
    EffectValidator.validate(effect)(player, resolver.resolve(player, effect), Plan.Settings.Deferred(mode), cache, TestShops.purchases)

  /** Nothing's wrong with an effect the first time, but there is when it's repeated */
  private def onlyOnce(effect: Effect, problem: String, mode: Mode = MainGame): Assertion = {
    problems(effect, player(), mode) shouldBe empty
    problems(effect, resolver.resolve(player(), effect), mode) shouldBe List(problem)
  }

  "EffectValidator" - {
    "buying from a shop" - {
      import TestShops.{bark, basket, buy, coins, feather, gone, knife, rope, skull}
      def holding(contents: (Item, Int)*) = player(contents.map((item, n) => (Kind.Inventory, item) -> n)*)

      "needs the inventory to hold what it costs" in {
        problems(buy(knife, 12), holding(coins -> 90)) shouldBe empty
        problems(buy(knife, 12), holding(coins -> 89)) shouldBe List("This costs 90 coins, but the inventory has only 89")
        problems(buy(knife, 12), player((Kind.Bank, coins) -> 90)) shouldBe List("This costs 90 coins, but the inventory has none")
        problems(buy(basket, 1), holding(bark -> 1)) shouldBe
          List("This costs 10 coins and 2 × Bark, but the inventory has no coins and only 1 × Bark")
        problems(buy(basket, 1), holding(coins -> 10)) shouldBe
          List("This costs 10 coins and 2 × Bark, but the inventory has no Bark")
      }

      "counts notes and unnoted items together" in {
        def problemsFor(notes: Int, unnoted: Int) = {
          val contents = Map((TestShops.logs.id, true) -> notes, (TestShops.logs.id, false) -> unnoted)
          val holder = player().copy(depositories = Map(Kind.Inventory -> Depository(contents, Kind.Inventory)))
          EffectValidator.validate(buy(knife, 1))(holder, TestShops.purchasesForLogs(holder, buy(knife, 1)), Plan.Settings.Deferred(MainGame), cache, TestShops.purchasesForLogs)
        }
        problemsFor(notes = 290, unnoted = 10) shouldBe empty
        problemsFor(notes = 280, unnoted = 15) shouldBe List("This costs 300 × Logs, but the inventory has only 295")
      }

      "says a cost of more than a stack holds" in {
        problems(buy(rope, 1000000000), holding(coins -> 5)).head shouldBe "This costs 3,000,000,000 coins, but the inventory has only 5"
      }

      "needs a shop that sells the item in the game mode" in {
        problems(buy(knife, 1).copy(shop = gone), holding(coins -> 9)) shouldBe
          List("This shop is no longer in the game, so the purchase is counted as free")
        problems(buy(TestShops.logs, 1), holding(coins -> 9)) shouldBe
          List("Bob's Bits doesn't sell Logs, so the purchase is counted as free")
        problems(buy(skull, 1), holding(coins -> 9)) shouldBe
          List("Bob's Bits only sells Skull in other game modes, so the purchase is counted as free")
      }

      "needs a whole number of bundles" in {
        problems(buy(feather, 200), holding(coins -> 10)) shouldBe empty
        problems(buy(feather, 150), holding(coins -> 10)) shouldBe
          List("Feather is only sold in lots of 100, so 150 will cost as much as 200")
      }

      "needs space in the inventory" in {
        problems(buy(knife, 27), holding(coins -> 1000)) shouldBe empty
        problems(buy(knife, 28), holding(coins -> 1000)) should have size 1
      }
    }

    "gaining xp needs the skill to be unlocked" in {
      problems(GainExp(Skill.Fishing, 1, Exp(10)), player()) shouldBe empty
      problems(GainExp(Skill.Cooking, 1, Exp(10)), player()) shouldBe List("Cooking isn't unlocked at this step")
    }

    "gaining xp until a target needs the skill to be unlocked, and short of the target" in {
      def toLevel(skill: Skill, level: Int) = GainExpToTarget(skill, ExpTarget.AtLevel(Level(level)), expEach = None)
      problems(toLevel(Skill.Fishing, 2), player()) shouldBe empty
      problems(toLevel(Skill.Cooking, 1), player()) shouldBe
        List("Cooking isn't unlocked at this step", "Cooking is already level 1 at this step, so this gains no xp")
    }

    "adding items needs room for them" in {
      def add(n: Int) = AddItem(logs.id, ItemChange.By(n), Kind.Inventory, note = false)
      problems(add(28), player()) shouldBe empty
      problems(add(29), player()) shouldBe List("This would fill 29 inventory slots, but there are only 28")
      problems(AddItem(logs.id, ItemChange.Fill, Kind.Inventory, note = false), player((Kind.Inventory, logs) -> 28)) shouldBe
        List("The inventory has no room for Logs at this step")
    }

    "adding items to the bank needs them to be bankable" in {
      def change(item: Item.ID, change: ItemChange, note: Boolean = false) = AddItem(item, change, Kind.Bank, note)
      val problem = "A big present can't be banked"
      problems(change(logs.id, ItemChange.By(1)), player()) shouldBe empty
      problems(change(present.id, ItemChange.By(1)), player()) shouldBe List(problem)
      problems(change(present.id, ItemChange.By(1), note = true), player()) shouldBe List(problem)
      problems(change(present.id, ItemChange.Fill), player()) should contain(problem)
      problems(AddItem(present.id, ItemChange.By(1), Kind.Inventory, note = false), player()) shouldBe empty
    }

    "removing items that can't be banked from the bank is how to put that right" in {
      def remove(change: ItemChange) = AddItem(present.id, change, Kind.Bank, note = false)
      val holding = player((Kind.Bank, present) -> 2)
      problems(remove(ItemChange.By(-1)), holding) shouldBe empty
      problems(remove(ItemChange.Empty), holding) shouldBe empty
    }

    "adding items as notes needs them to be noteable" in {
      def change(item: Item.ID, change: ItemChange, note: Boolean = true) = AddItem(item, change, Kind.Inventory, note)
      problems(change(logs.id, ItemChange.By(1)), player()) shouldBe empty
      problems(change(stone.id, ItemChange.By(1)), player()) shouldBe List("Stone can't be noted")
      problems(change(stone.id, ItemChange.By(1), note = false), player()) shouldBe empty
    }

    "removing notes of items that can't be noted is how to put that right" in {
      def change(change: ItemChange) = AddItem(stone.id, change, Kind.Inventory, note = true)
      val holding = resolver.resolve(player(), change(ItemChange.By(2)))
      problems(change(ItemChange.By(-1)), holding) shouldBe empty
      problems(change(ItemChange.Empty), holding) shouldBe empty
    }

    "removing items needs them to be held" in {
      def remove(change: ItemChange) = AddItem(logs.id, change, Kind.Inventory, note = false)
      problems(remove(ItemChange.By(-2)), player((Kind.Inventory, logs) -> 2)) shouldBe empty
      problems(remove(ItemChange.By(-2)), player((Kind.Inventory, logs) -> 1)) shouldBe
        List("The inventory has 1 × Logs at this step, short of 2")
      problems(remove(ItemChange.Empty), player()) shouldBe List("The inventory has no Logs at this step")
    }

    "removing items isn't blamed for a place that was already overfull" in {
      problems(AddItem(logs.id, ItemChange.By(-1), Kind.Inventory, note = false), player((Kind.Inventory, logs) -> 40)) shouldBe empty
    }

    "moving items" - {
      def bank(item: Item, quantity: ItemQuantity) =
        MoveItem(item.id, quantity, Kind.Inventory, notedInSource = false, Kind.Bank, noteInTarget = false)
      def withdraw(n: Int) =
        MoveItem(logs.id, ItemQuantity.Exact(n), Kind.Bank, notedInSource = false, Kind.Inventory, noteInTarget = false)
      def equip(item: Item, slot: EquipmentSlot) =
        MoveItem(item.id, ItemQuantity.Exact(1), Kind.Inventory, notedInSource = false, slot, noteInTarget = false)

      "needs them to be held" in {
        problems(bank(logs, ItemQuantity.Exact(2)), player((Kind.Inventory, logs) -> 2)) shouldBe empty
        problems(bank(logs, ItemQuantity.Exact(2)), player((Kind.Inventory, logs) -> 1)) shouldBe
          List("The inventory has 1 × Logs at this step, short of 2")
        problems(bank(logs, ItemQuantity.Max), player()) shouldBe List("The inventory has no Logs at this step")
      }

      "needs the game to allow it" in {
        problems(bank(present, ItemQuantity.Exact(1)), player((Kind.Inventory, present) -> 1)) shouldBe List("A big present can't be banked")
      }

      "needs room where they're going" in {
        problems(withdraw(28), player((Kind.Bank, logs) -> 100)) shouldBe empty
        problems(withdraw(29), player((Kind.Bank, logs) -> 100)) shouldBe List("This would fill 29 inventory slots, but there are only 28")
      }

      "needs room for whatever equipping them takes off" in {
        def wearingBoth(spare: Int) = player(
          (EquipmentSlot.Weapon, axe) -> 1,
          (EquipmentSlot.Shield, shield) -> 1,
          (Kind.Inventory, greatsword) -> 1,
          (Kind.Inventory, logs) -> (27 - spare)
        )
        problems(equip(greatsword, EquipmentSlot.Weapon), wearingBoth(spare = 1)) shouldBe empty
        problems(equip(greatsword, EquipmentSlot.Weapon), wearingBoth(spare = 0)) shouldBe
          List("This would fill 29 inventory slots, but there are only 28")
      }

      "needs room in the inventory for what's taken off that can't be banked" in {
        val equipAxe = MoveItem(axe.id, ItemQuantity.Exact(1), Kind.Bank, notedInSource = false, EquipmentSlot.Weapon, noteInTarget = false)
        def wearing(item: Item, held: Int) =
          player((EquipmentSlot.Weapon, item) -> 1, (Kind.Bank, axe) -> 1, (Kind.Inventory, logs) -> held)
        problems(equipAxe, wearing(relic, held = 27)) shouldBe empty
        problems(equipAxe, wearing(relic, held = 28)) shouldBe List("This would fill 29 inventory slots, but there are only 28")
        problems(equipAxe, wearing(greatsword, held = 28)) shouldBe empty
      }

      "isn't blamed for an inventory that was already overfull when it adds nothing to it" in {
        val held = player((Kind.Inventory, axe) -> 1, (Kind.Inventory, logs) -> 30)
        problems(equip(axe, EquipmentSlot.Weapon), held) shouldBe empty
      }
    }

    "depositing everything needs something to deposit, and room in the bank" in {
      problems(DepositAll(DepositSource.Inventory), player((Kind.Inventory, logs) -> 5)) shouldBe empty
      problems(DepositAll(DepositSource.Inventory), player()) shouldBe List("The inventory has nothing to bank at this step")

      val fillers = (1000 until 1900).map(id => item(id, s"Filler $id"))
      val fullBank = player((fillers.map(filler => (Kind.Bank, filler) -> 1) :+ ((Kind.Inventory, logs) -> 1))*)
      val bigCache = cache.copy(items = cache.items ++ fillers.map(i => i.id -> i))
      val deposit = DepositAll(DepositSource.Inventory)
      EffectValidator.validate(deposit)(fullBank, EffectResolver(List.empty, _ => 0, bigCache, Purchases.none).resolve(fullBank, deposit), Plan.Settings.Deferred(MainGame), bigCache, Purchases.none) shouldBe
        List("This would fill 901 bank slots, but there are only 900")
    }

    "a bank PIN can only be set once" in
      onlyOnce(SetBankPin, "A bank PIN is already set")

    "blocks of bank space have to be bought in order, and paid for" in {
      problems(BuyBankSpace(2), player()) shouldBe List(
        "Block 1 of bank space has to be bought before block 2",
        "Block 2 costs 2,000,000 coins, but you can't afford that"
      )
    }

    "a skill can be unlocked at any time" in {
      problems(UnlockSkill(Skill.Fishing), player()) shouldBe empty
    }

    "a quest can only be completed once" in
      onlyOnce(CompleteQuest(1), "Cook's Assistant has already been completed")

    "a diary task can only be completed once" in
      onlyOnce(CompleteDiaryTask(1), "\"Pick a flower\" has already been completed")

    "a grid tile can only be completed once, in the mode that has a grid" in {
      onlyOnce(CompleteGridTile(1), "\"Fill a tile\" has already been completed", GridMaster)
      problems(CompleteGridTile(1), player()) shouldBe
        List("The task \"Fill a tile\" is not available in your configured game mode")
    }

    "a league task can only be completed once, in a league that has it" in {
      onlyOnce(CompleteLeagueTask(1), "\"Do a task\" has already been completed", LeaguesI)
      val elsewhere = List("The task \"Do a task\" is not available in your configured game mode")
      problems(CompleteLeagueTask(1), player(), LeaguesII) shouldBe elsewhere
      problems(CompleteLeagueTask(1), player()) shouldBe elsewhere
    }
  }
}
