package com.leagueplans.ui.projection.calculation

import cats.data.NonEmptyList
import com.leagueplans.common.model.{EquipmentType, InfoboxKey, Item, Skill}
import com.leagueplans.ui.model.common.forest.Forest
import com.leagueplans.ui.model.plan.*
import com.leagueplans.ui.model.plan.Effect.{AddItem, MoveItem}
import com.leagueplans.ui.model.plan.Requirement.{Holds, Where}
import com.leagueplans.ui.model.plan.StopCondition.{Comparison, ItemCount, ItemForms, ItemLocation}
import com.leagueplans.ui.model.plan.merge.StepEffects
import com.leagueplans.ui.model.player.item.Depository.Kind
import com.leagueplans.ui.model.player.item.Depository.Kind.EquipmentSlot
import com.leagueplans.ui.model.player.item.{ItemRoute, RetiredItems}
import com.leagueplans.ui.model.player.league.LeagueStatus
import com.leagueplans.ui.model.player.mode.MainGame
import com.leagueplans.ui.model.player.skill.{Level, Stats}
import com.leagueplans.ui.model.player.{Cache, GridStatus, LazyItems, Player}
import com.leagueplans.ui.projection.calculation.loops.{LoopMessages, LoopTally}
import com.leagueplans.ui.projection.model.{LoopProblem, LoopRun, StepError}
import com.leagueplans.ui.model.player.shop.Purchases
import com.leagueplans.ui.model.player.item.ItemRules
import io.circe.scalajs.convertJsonToJs
import io.circe.syntax.EncoderOps
import org.scalajs.dom.AbortController
import org.scalajs.macrotaskexecutor.MacrotaskExecutor
import org.scalatest.freespec.AsyncFreeSpec
import org.scalatest.matchers.should.Matchers

import scala.concurrent.{ExecutionContext, Future}
import scala.scalajs.js

/** What becomes of a plan that uses items the data doesn't have */
final class UnknownItemsTest extends AsyncFreeSpec with Matchers {
  override implicit val executionContext: ExecutionContext = MacrotaskExecutor.Implicits.global

  private def item(id: Int, name: String, equipmentType: EquipmentType): Item =
    Item(
      Item.ID(id),
      gameID = None,
      name,
      examine = "",
      NonEmptyList.one((Item.Image.Bin(1), Item.Image.Path(s"$id/1.png"))),
      Item.Bankable.Yes(stacks = true),
      stackable = false,
      noteable = true,
      Some(equipmentType),
      infobox = InfoboxKey(id, List.empty)
    )

  private val sword = item(1, "Sword", EquipmentType.Weapon)
  private val shield = item(2, "Shield", EquipmentType.Shield)
  private val unknown = Item.ID(900)

  private val cache = Cache(
    LazyItems(js.Array(List(sword, shield).map(item => convertJsonToJs(item.asJson).asInstanceOf[js.Dynamic])*), RetiredItems.none),
    Map.empty, Map.empty, Map.empty, Map.empty
  )
  private val resolver = EffectResolver(List.empty, _ => 0, cache, Purchases.none)
  private val player = Player(Stats(), Map.empty, Set.empty, Set.empty, LeagueStatus(0, Set.empty, Skill.values.toSet), GridStatus(Set.empty))

  private val problem = "This plan uses an item that this version of the planner doesn't know"

  private def add(item: Item.ID, n: Int = 1, noted: Boolean = false): Effect =
    AddItem(item, ItemChange.By(n), Kind.Inventory, noted)
  private def move(item: Item.ID, from: Kind, to: Kind): Effect =
    MoveItem(item, ItemQuantity.Exact(1), from, notedInSource = false, to, noteInTarget = false)
  private def equip(item: Item.ID, slot: EquipmentSlot): Effect =
    move(item, Kind.Inventory, slot)

  private def step(effects: Effect*)(requirements: Requirement*): Step =
    Step(
      Step.ID.fromString("step"),
      StepDetails("step").copy(directEffects = EffectList(effects.toList), requirements = requirements.toList)
    )

  private def errors(step: Step): Future[List[StepError]] =
    new StepErrorFinder(Plan.Settings.Deferred(MainGame), player, resolver, cache)
      .findAsync(Forest.from(Map(step.id -> step), Map.empty, List(step.id)), new AbortController().signal)
      .map(_.get.errors.getOrElse(step.id, List.empty))

  private def replay(effects: Effect*): Player =
    effects.foldLeft(player)(resolver.resolve)

  "Unknown items" - {
    "are replayed like any other" in {
      val after = replay(add(unknown, 5), move(unknown, Kind.Inventory, Kind.Bank))
      after.get(Kind.Inventory).count(unknown, noted = false) shouldBe 4
      after.get(Kind.Bank).count(unknown, noted = false) shouldBe 1
      cache.itemise(after.get(Kind.Inventory)).map(_.item.fullName) shouldBe List("Unknown item #900")
    }

    "are a problem for each part of a step that uses one, and nothing else" - {
      "effects" in {
        val (known, first, second) = (add(sword.id), add(unknown, 40), move(unknown, Kind.Inventory, Kind.Bank))
        errors(step(known, first, second)()).map(_ shouldBe List(
          StepError(StepError.Source.Effect(1, first), problem),
          StepError(StepError.Source.Effect(2, second), problem)
        ))
      }

      "adding to the bank, which may be possible" in {
        val bank = AddItem(unknown, ItemChange.By(1), Kind.Bank, note = false)
        errors(step(bank)()).map(_ shouldBe List(StepError(StepError.Source.Effect(0, bank), problem)))
      }

      "requirements, even if another choice is met" in {
        val requirement = Requirement.Or(Requirement.SkillLevel(Skill.Agility, Level(1)), Holds(unknown, Where.Inventory))
        errors(step()(requirement)).map(_ shouldBe List(StepError(StepError.Source.Requirement(0, requirement), problem)))
      }

      "repeat conditions" in {
        val until = Repetitions.Until(
          ItemCount(unknown, ItemLocation.Inventory, ItemForms.Unnoted, Comparison.AtLeast, 3, stopBefore = false),
          max = None
        )
        val repeated = step(add(unknown))().deepCopy(repetitions = until)
        errors(repeated).map(_ shouldBe List(
          StepError(StepError.Source.Repetitions(until), problem),
          StepError(StepError.Source.Effect(0, add(unknown)), problem)
        ))
      }

      "a step that repeats, once" in {
        errors(step(add(unknown))().deepCopy(repetitions = Repetitions.Fixed(3))).map(_.map(_.message) shouldBe List(problem))
      }

      "adding until full, which may be possible" in {
        val fill = AddItem(unknown, ItemChange.Fill, Kind.Inventory, note = false)
        replay(fill).get(Kind.Inventory).count(unknown, noted = false) shouldBe 28
        errors(step(fill, move(unknown, Kind.Inventory, Kind.Bank))()).map(_.map(_.message) shouldBe List(problem, problem))
      }
    }

    "aren't merged when a step is edited, as what that comes to depends on the item" in {
      val fill = AddItem(unknown, ItemChange.Fill, Kind.Inventory, note = false)
      val effects = List(
        List(fill, fill),
        List(add(unknown), equip(unknown, EquipmentSlot.Weapon), equip(unknown, EquipmentSlot.Weapon)),
        List(move(unknown, Kind.Inventory, Kind.Bank), MoveItem(unknown, ItemQuantity.Max, Kind.Inventory, false, Kind.Bank, false))
      ).map(EffectList(_))
      effects.map(StepEffects.reconcile(_, Some(player), ItemRules(cache.items, Purchases.none))) shouldBe effects
    }

    "can be moved in and out of the slot that a move has them in" in {
      val equipping = new MoveItem(unknown, ItemQuantity.Exact(1), Kind.Inventory, false, EquipmentSlot.Head, false)
      ItemRoute.allFor(equipping, cache.items(unknown)) should contain theSameElementsAs
        ItemRoute.allFor(cache.items(sword.id).copy(equipmentType = Some(EquipmentType.Head)))
    }

    "in a repeat condition are named by the row that shows it, even if the step stops as it should" in {
      val count = ItemCount(unknown, ItemLocation.Inventory, ItemForms.Unnoted, Comparison.AtLeast, 3, stopBefore = false)
      val tally = LoopTally.empty[Step.ID].add(LoopRun(3, LoopRun.Outcome.Met(List(count)), List.empty), path = List.empty)
      LoopMessages.summarise(tally, count, "step", _ => None, cache).problems shouldBe
        List(LoopProblem(problem, List.empty, places = 0, List(count)))
    }

    "are taken to belong in the slot that the plan has them in" - {
      "so equipping one is only a problem because it's unknown" in {
        errors(step(add(unknown), equip(unknown, EquipmentSlot.Head))()).map(_.map(_.message) shouldBe List(problem, problem))
      }

      "so equipping one takes off what's there" in {
        val after = replay(add(sword.id), equip(sword.id, EquipmentSlot.Weapon), add(unknown), equip(unknown, EquipmentSlot.Weapon))
        after.get(EquipmentSlot.Weapon).contents shouldBe Map((unknown, false) -> 1)
        after.get(Kind.Inventory).contents shouldBe Map((sword.id, false) -> 1)
      }

      "so another item can replace it" in {
        val after = replay(add(unknown), equip(unknown, EquipmentSlot.Weapon), add(sword.id), equip(sword.id, EquipmentSlot.Weapon))
        after.get(EquipmentSlot.Weapon).contents shouldBe Map((sword.id, false) -> 1)
        after.get(Kind.Inventory).contents shouldBe Map((unknown, false) -> 1)
      }

      "and to need one hand" in {
        val after = replay(add(unknown), equip(unknown, EquipmentSlot.Weapon), add(shield.id), equip(shield.id, EquipmentSlot.Shield))
        after.get(EquipmentSlot.Weapon).contents shouldBe Map((unknown, false) -> 1)
        after.get(EquipmentSlot.Shield).contents shouldBe Map((shield.id, false) -> 1)
      }

      "so they can be required there" in {
        val wearing = replay(add(unknown), equip(unknown, EquipmentSlot.Head))
        val requirement = Holds(unknown, Where.Equipped)
        validation.RequirementValidator.validate(requirement)(wearing, Plan.Settings.Deferred(MainGame), cache) shouldBe empty
        validation.RequirementValidator.validate(requirement)(player, Plan.Settings.Deferred(MainGame), cache) shouldBe
          List("Unknown item #900 isn't worn at the start of this step")
      }
    }
  }
}
