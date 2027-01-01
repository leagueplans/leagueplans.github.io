package com.leagueplans.ui.projection.calculation

import cats.data.NonEmptyList
import com.leagueplans.common.model.{EquipmentType, InfoboxKey, Item, RetiredItem, Skill}
import com.leagueplans.ui.model.common.forest.Forest
import com.leagueplans.ui.model.plan.*
import com.leagueplans.ui.model.plan.Effect.{AddItem, MoveItem}
import com.leagueplans.ui.model.plan.Requirement.{Holds, Where}
import com.leagueplans.ui.model.plan.StopCondition.{Comparison, ItemCount, ItemForms, ItemLocation}
import com.leagueplans.ui.model.player.item.Depository.Kind
import com.leagueplans.ui.model.player.item.RetiredItems
import com.leagueplans.ui.model.player.league.LeagueStatus
import com.leagueplans.ui.model.player.mode.MainGame
import com.leagueplans.ui.model.player.skill.{Level, Stats}
import com.leagueplans.ui.model.player.{Cache, GridStatus, LazyItems, Player}
import com.leagueplans.ui.projection.calculation.loops.{LoopMessages, LoopTally}
import com.leagueplans.ui.projection.model.{LoopProblem, LoopRun, StepError}
import com.leagueplans.ui.model.player.shop.Purchases
import io.circe.scalajs.convertJsonToJs
import io.circe.syntax.EncoderOps
import org.scalajs.dom.AbortController
import org.scalajs.macrotaskexecutor.MacrotaskExecutor
import org.scalatest.freespec.AsyncFreeSpec
import org.scalatest.matchers.should.Matchers

import scala.concurrent.{ExecutionContext, Future}
import scala.scalajs.js

/** What becomes of a plan that uses items the game no longer has */
final class GoneItemsTest extends AsyncFreeSpec with Matchers {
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
  private val boatDeed = item(900, "Boat deed", EquipmentType.Head)
  private val whistle = item(901, "Whistle", EquipmentType.Neck)
  private val retired = RetiredItems(List(RetiredItem.Gone(boatDeed), RetiredItem.Gone(whistle)))

  private val cache = Cache(
    LazyItems(js.Array(convertJsonToJs(sword.asJson).asInstanceOf[js.Dynamic]), retired),
    Map.empty, Map.empty, Map.empty, Map.empty, retired
  )
  private val resolver = EffectResolver(List.empty, _ => 0, cache, Purchases.none)
  private val player = Player(Stats(), Map.empty, Set.empty, Set.empty, LeagueStatus(0, Set.empty, Skill.values.toSet), GridStatus(Set.empty))

  private val problem = "Boat deed is no longer in the game"

  private def add(item: Item.ID, n: Int = 1): Effect =
    AddItem(item, ItemChange.By(n), Kind.Inventory, note = false)
  private def move(item: Item.ID, from: Kind, to: Kind): Effect =
    MoveItem(item, ItemQuantity.Exact(1), from, notedInSource = false, to, noteInTarget = false)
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

  "Gone items" - {
    "are replayed and shown as they were" in {
      val after = replay(add(boatDeed.id, 5), move(boatDeed.id, Kind.Inventory, Kind.Bank))
      after.get(Kind.Inventory).count(boatDeed.id, noted = false) shouldBe 4
      after.get(Kind.Bank).count(boatDeed.id, noted = false) shouldBe 1
      cache.itemise(after.get(Kind.Bank)).map(_.item) shouldBe List(boatDeed)
    }

    "are a problem for each part of a step that uses one, and nothing else" - {
      "effects" in {
        val (known, first, second) = (add(sword.id), add(boatDeed.id), move(boatDeed.id, Kind.Inventory, Kind.Bank))
        errors(step(known, first, second)()).map(_ shouldBe List(
          StepError(StepError.Source.Effect(1, first), problem),
          StepError(StepError.Source.Effect(2, second), problem)
        ))
      }

      "requirements, once for each item" in {
        def holds(item: Item.ID) = Holds(item, Where.Inventory)
        val requirement = Requirement.Or(
          Requirement.SkillLevel(Skill.Agility, Level(1)),
          Requirement.And(holds(boatDeed.id), Requirement.And(holds(whistle.id), holds(boatDeed.id)))
        )
        errors(step()(requirement)).map(_ should contain theSameElementsAs List(
          StepError(StepError.Source.Requirement(0, requirement), problem),
          StepError(StepError.Source.Requirement(0, requirement), "Whistle is no longer in the game")
        ))
      }

      "repeat conditions" in {
        val count = ItemCount(boatDeed.id, ItemLocation.Inventory, ItemForms.Unnoted, Comparison.AtLeast, 3, stopBefore = false)
        val until = Repetitions.Until(count, max = None)
        errors(step(add(boatDeed.id))().deepCopy(repetitions = until)).map(_ shouldBe List(
          StepError(StepError.Source.Repetitions(until), problem),
          StepError(StepError.Source.Effect(0, add(boatDeed.id)), problem)
        ))
      }
    }

    "in repeat conditions are named apart from items that aren't known" in {
      def count(item: Int) =
        ItemCount(Item.ID(item), ItemLocation.Inventory, ItemForms.Unnoted, Comparison.AtLeast, 3, stopBefore = false)
      val condition = StopCondition.And(count(900), StopCondition.And(count(999), count(1)))
      val tally = LoopTally.empty[Step.ID].add(LoopRun(3, LoopRun.Outcome.Met(List.empty), List.empty), path = List.empty)
      LoopMessages.summarise(tally, condition, "step", _ => None, cache).problems shouldBe List(
        LoopProblem(problem, List.empty, places = 0, List(count(900))),
        LoopProblem("This plan uses an item that this version of the planner doesn't know", List.empty, places = 0, List(count(999)))
      )
    }
  }
}
